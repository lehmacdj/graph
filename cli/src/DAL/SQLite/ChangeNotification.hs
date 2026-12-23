{-# LANGUAGE CPP #-}

-- | The Darwin notification @io.github.lehmacdj.graph.changed@
-- (docs/storage-sync-next/local-database.md), which every process
-- that uses a SQLite graph posts after it committed something that another
-- one may care about. It carries no data and only means "the database
-- changed, look again"; nothing is lost when one is missed, since what it
-- announces is in the database. Elsewhere than on Apple platforms, where
-- nothing listens for it, posting it does nothing, and none comes.
module DAL.SQLite.ChangeNotification
  ( changeNotificationName,
    postChange,
    listeningForChanges,
  )
where

import MyPrelude
#if defined(darwin_HOST_OS)
import Control.Concurrent (threadWaitRead)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import System.Posix.IO (FdOption (NonBlockingRead), fdReadBuf, setFdOption)
import System.Posix.Types (Fd (..))
#else
import Control.Concurrent (threadDelay)
#endif

changeNotificationName :: String
changeNotificationName = "io.github.lehmacdj.graph.changed"

-- | Post the notification
postChange :: IO ()

-- | Run an action that can wait for the next notification with what it is
-- given. One that comes from when the action begins is not missed: the next
-- wait ends at once.
listeningForChanges :: (IO () -> IO a) -> IO a

#if defined(darwin_HOST_OS)
postChange = void $ withCString changeNotificationName c_notify_post

foreign import capi unsafe "notify.h notify_post"
  c_notify_post :: CString -> IO Word32

listeningForChanges action =
  bracket register (void . c_notify_cancel . snd) \(fd, _) -> do
    setFdOption fd NonBlockingRead True
    action do
      threadWaitRead fd
      -- each is 4 bytes; those that came together count as one
      void $ allocaBytes 1024 \buffer -> fdReadBuf fd buffer 1024
  where
    register =
      withCString changeNotificationName \name ->
        alloca \fd -> alloca \token -> do
          status <- c_notify_register name fd 0 token
          when (status /= 0) . throwIO . userError $
            "can't listen for changes of the graph (notify_register_file_descriptor: "
              <> show status
              <> ")"
          (,) <$> (Fd <$> peek fd) <*> peek token

foreign import capi unsafe "notify.h notify_register_file_descriptor"
  c_notify_register :: CString -> Ptr CInt -> CInt -> Ptr CInt -> IO Word32

-- | This closes the descriptor too.
foreign import capi unsafe "notify.h notify_cancel"
  c_notify_cancel :: CInt -> IO Word32

#else
postChange = pure ()

listeningForChanges action = action (forever (threadDelay maxBound))
#endif

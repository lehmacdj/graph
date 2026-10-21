{-# LANGUAGE CPP #-}

-- | The Darwin notification @io.github.lehmacdj.graph.changed@
-- (docs/storage-sync.md, "Processes on one device"), which every process
-- that uses a SQLite graph posts after it committed something that another
-- one may care about. It carries no data and only means "the database
-- changed, look again"; nothing is lost when one is missed, since what it
-- announces is in the database. Elsewhere than on Apple platforms, where
-- there is no sync engine, posting it does nothing.
module DAL.SQLite.ChangeNotification
  ( changeNotificationName,
    postChange,
    withChangeNotifications,
  )
where

import MyPrelude
#if defined(darwin_HOST_OS)
import Control.Concurrent (threadWaitRead)
import Error.UserError
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import System.Posix.IO (fdReadBuf)
import System.Posix.Types (Fd (..))
#else
import Control.Concurrent (threadDelay)
#endif

changeNotificationName :: String
changeNotificationName = "io.github.lehmacdj.graph.changed"

-- | Post the notification
postChange :: IO ()

-- | Run an action registered for the notification, given how to wait for
-- it: until the notification has been posted since the last wait (or the
-- registration), or for at most the given number of microseconds. Whoever
-- waits for something registers before it asks for it, and looks once
-- after asking, so that it doesn't miss the answer.
withChangeNotifications :: ((Int -> IO ()) -> IO a) -> IO a

#if defined(darwin_HOST_OS)
postChange = void $ withCString changeNotificationName c_notify_post

withChangeNotifications action = bracket register unregister \(fd, _) ->
  action \microseconds -> when (microseconds > 0) do
    posted <- timeout microseconds (threadWaitRead fd)
    -- each posting is 4 bytes to read; reading what is there now keeps
    -- them from waking the next wait
    when (isJust posted) . allocaBytes 512 $ \buffer ->
      void (fdReadBuf fd buffer 512)
  where
    register = withCString changeNotificationName \name ->
      alloca \fdOut -> alloca \tokenOut -> do
        status <- c_notify_register_file_descriptor name fdOut 0 tokenOut
        unless (status == 0) . throwIO . OtherError $
          "can't wait for the sync service: registering for its"
            <> " notification failed (notify-status "
            <> tshow status
            <> ")"
        (,) <$> (Fd <$> peek fdOut) <*> peek tokenOut
    -- which closes the descriptor too
    unregister (_, token) = void (c_notify_cancel token)

foreign import capi unsafe "notify.h notify_post"
  c_notify_post :: CString -> IO Word32

foreign import capi unsafe "notify.h notify_register_file_descriptor"
  c_notify_register_file_descriptor ::
    CString -> Ptr CInt -> CInt -> Ptr CInt -> IO Word32

foreign import capi unsafe "notify.h notify_cancel"
  c_notify_cancel :: CInt -> IO Word32
#else
postChange = pure ()

withChangeNotifications action =
  action \microseconds -> when (microseconds > 0) (threadDelay microseconds)
#endif

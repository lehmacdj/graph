{-# LANGUAGE CPP #-}

-- | The Darwin notification @io.github.lehmacdj.graph.changed@
-- (docs/storage-sync.md at 809106c0, "Processes on one device"), which every process
-- that uses a SQLite graph posts after it committed something that another
-- one may care about. It carries no data and only means "the database
-- changed, look again"; nothing is lost when one is missed, since what it
-- announces is in the database. Elsewhere than on Apple platforms, where
-- nothing listens for it, posting it does nothing.
module DAL.SQLite.ChangeNotification
  ( changeNotificationName,
    postChange,
  )
where

import MyPrelude
#if defined(darwin_HOST_OS)
import Foreign.C.String (CString, withCString)
#endif

changeNotificationName :: String
changeNotificationName = "io.github.lehmacdj.graph.changed"

-- | Post the notification
postChange :: IO ()

#if defined(darwin_HOST_OS)
postChange = void $ withCString changeNotificationName c_notify_post

foreign import capi unsafe "notify.h notify_post"
  c_notify_post :: CString -> IO Word32

#else
postChange = pure ()
#endif

-- | Signals that arrive while the runtime collects garbage
module System.HeldSignals (holdNoSignals) where

#include "Rts.h"

import Foreign (Ptr, pokeByteOff)
import Foreign.C.Types (CBool (..))
import MyPrelude

-- | From now on, handle signals when they arrive, also while the runtime
-- collects garbage. For the start of a program.
--
-- The GHC runtime blocks every signal that has a Haskell handler (the one that
-- it installs for SIGINT itself included) for the length of each garbage
-- collection, with @sigprocmask@, which on macOS blocks it in every thread of
-- the process. A signal that arrives then is held by the system for the first
-- thread of the process, the main one, and the end of the collection does not
-- tell that thread: it gets the signal when it next wakes for some other
-- reason. While it waited for other threads that copied files, or for a line to
-- be entered, Ctrl-C and SIGTERM did nothing.
--
-- The threaded runtime needs no such block: its handler only writes the signal
-- to a pipe, which a Haskell thread reads once the collection is over. It
-- blocks only if this flag is set (@rts/sm/GC.c@). After the start, the flag
-- (@--install-signal-handlers@) otherwise only decides whether the handlers are
-- taken back as the process ends (@rts/RtsStartup.c@, in GHC 9.12.5). So
-- clearing it then changes nothing else, as leaving the handlers out from the
-- start would.
holdNoSignals :: IO ()
holdNoSignals =
  pokeByteOff rtsFlags #{offset RTS_FLAGS, MiscFlags.install_signal_handlers} (CBool 0)

foreign import ccall "&RtsFlags" rtsFlags :: Ptr ()

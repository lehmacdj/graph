-- | @ge@ runs Haskell code on one core at a time (one capability of GHC's
-- runtime), because on ARM the runtime can crash when it uses several.
--
-- A top-level value that is computed when it is first used (a CAF) becomes
-- an indirection then: the runtime writes where the value is, and after that
-- that it is an indirection. The code that applies an unknown function
-- (@stg_ap_ppp@ and the like, made by @utils/genapply@) reads the two in the
-- opposite order without the barrier that Note [Heap memory barriers] in the
-- runtime's @SMP.h@ asks for. An ARM processor may then see the indirection
-- and still a null pointer for the value, if another core is just writing
-- them, and the program ends with SIGSEGV. The threads that write the files
-- of a change met this: they encode the first nodes at the same time.
--
-- Seen with GHC 9.10.3; the code was the same in 9.14.1. A crash is too rare
-- to test for, so this tests what prevents it.
module System.OneCapabilitySpec (spec_oneCapability) where

import MyPrelude
import System.Environment (getEnvironment)
import System.Process.Typed
import Utils.Testing

spec_oneCapability :: Spec
spec_oneCapability =
  it "runs Haskell code on one core at a time" do
    environment <- getEnvironment
    -- the statistics of the runtime name the number of capabilities
    (_, _, statistics) <-
      readProcess $
        proc "ge" ["+RTS", "-s", "-RTS", "--help"]
          & setEnv (filter ((/= "GHCRTS") . fst) environment)
    unpack (decodeUtf8 (toStrict statistics)) `shouldContain` "using -N1)"

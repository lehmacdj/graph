{-# LANGUAGE CPP #-}

-- | External testing utilities that only depend on ClassyPrelude and testing libraries.
-- This module can be imported by MyPrelude modules without creating cyclic dependencies.
module Utils.Testing.External
  ( module X,
    onMacOS,
  )
where

import ClassyPrelude
import Test.Hspec as X (Spec, describe, it)
import Test.Hspec.Expectations as X
import Test.Tasty as X
import Test.Tasty.HUnit as X
import Test.Tasty.QuickCheck as X hiding (Fixed (..), Witness (..), label, witness, witnesses)

-- | Tests that need something that only macOS has, which don't run elsewhere:
-- @onMacOS . it "does this" $ ...@
onMacOS :: Spec -> Spec
#ifdef darwin_HOST_OS
onMacOS = id
#else
onMacOS _ = pure ()
#endif

{-# LANGUAGE TemplateHaskell #-}
-- (whenever anything of the package is compiled: see 'programAtBuild')
{-# OPTIONS_GHC -fforce-recomp #-}

-- | Only this module has the commit, so a new one compiles nothing else
module Main (main) where

import Executable.GraphEditor
import MyPrelude
import Utils.ProgramAtBuild

main :: IO ()
main = geMain $programAtBuild

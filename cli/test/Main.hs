module Main (main) where

import Executable.GraphEditor (testsOrSignalledChild)
import MyPrelude
import Spec qualified
import System.Environment qualified as Environment

main :: IO ()
main = Environment.getArgs >>= testsOrSignalledChild Spec.main

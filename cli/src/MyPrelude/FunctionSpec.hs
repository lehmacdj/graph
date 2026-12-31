module MyPrelude.FunctionSpec where

import MyPrelude
import Utils.Testing

spec_shortCircuit :: Spec
spec_shortCircuit = do
  let ran action = do
        names <- newIORef []
        result <- action \(name :: Int, result) -> modifyIORef' names (name :) >> pure result
        (result :: Bool,) . reverse <$> readIORef names
  it "runs only what decides" do
    ran (\run -> run (1, False) <&&> run (2, True)) `shouldReturn` (False, [1])
    ran (\run -> run (1, True) <&&> run (2, False)) `shouldReturn` (False, [1, 2])
    ran (\run -> run (1, True) <||> run (2, False)) `shouldReturn` (True, [1])
    ran (\run -> run (1, False) <||> run (2, True)) `shouldReturn` (True, [1, 2])
    ran (\run -> anyM run [(1, False), (2, True), (3, True)]) `shouldReturn` (True, [1, 2])
    ran (\run -> allM run [(1, True), (2, False), (3, True)]) `shouldReturn` (False, [1, 2])

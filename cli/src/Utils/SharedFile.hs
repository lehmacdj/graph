-- | The definitions that every implementation of the graph uses
-- (shared/README.md)
module Utils.SharedFile (sharedFile) where

import Language.Haskell.TH (Exp, Q, stringE)
import Language.Haskell.TH.Syntax (addDependentFile, runIO)
import MyPrelude

-- | The text of a file in @shared/@, as a literal
sharedFile :: FilePath -> Q Exp
sharedFile name = do
  let path = "../shared" </> name
  addDependentFile path
  runIO (readFileUtf8 path) >>= stringE . unpack

{-# LANGUAGE TemplateHaskell #-}

module Effect.IOWrapper.DisplayImage where

import Error.Catching (embedCatchingErrors)
import Error.UserError
import MyPrelude
import System.IO.Term.Image

data DisplayImage :: Effect where
  -- | print a LBS as an image
  DisplayImage :: LByteString -> DisplayImage m ()

makeEffect ''DisplayImage

interpretDisplayImageIO ::
  (Members [Error UserError, IOE] effs) =>
  Eff (DisplayImage : effs) a ->
  Eff effs a
interpretDisplayImageIO = interpret \_ -> \case
  DisplayImage i -> embedCatchingErrors $ printImage i

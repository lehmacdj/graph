{-# OPTIONS_GHC -Wno-orphans #-}

-- | For tests: a string is the label of a graph whose labels are texts
-- ("Graph.TextLabels"). Only specs import this, so that no command can take a
-- text for a label without looking up which label the text finds.
module Utils.Testing.TextLabels (edgeText) where

import Models.Label
import Models.PathPattern.Residuate (EdgeLabel (..))
import MyPrelude

instance IsString KnownLabel where
  fromString = textLabel . pack

instance IsString EdgeLabel where
  fromString = OfGraph . fromString

edgeText :: EdgeLabel -> Text
edgeText = \case
  OfGraph l -> labelAsTyped l
  NewPlain t -> t

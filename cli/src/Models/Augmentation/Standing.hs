-- | What a listing says of a node that needs the user's attention, in a graph
-- that several devices change (docs/storage-sync-next/data-conflicts-in-use.md
-- and commands-that-rearrange-facts.md, "Stubs")
module Models.Augmentation.Standing where

import MyPrelude

data Standing = Standing
  { -- | how many different contents its data is in conflict between, 0 if it
    -- is not in conflict
    contents :: Int,
    -- | the node was merged into another, and has something new
    isReappeared :: Bool
  }
  deriving stock (Eq, Show, Generic)

standingMarkers :: Standing -> [Text]
standingMarkers s =
  ["(data in conflict)" | s.contents > 0]
    <> ["(merged, has new changes)" | s.isReappeared]

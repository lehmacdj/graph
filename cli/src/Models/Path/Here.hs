-- | Where in a command line a label stands, for its completion: the nodes at
-- which the command runs, and the path that leads to it. What an @&@ joins with
-- the label isn't part of that: the path may go on after the label, and whether it
-- can meet the other sides then would take a search of any length.
module Models.Path.Here where

import Models.Path
import MyPrelude

data Here path = Here
  { -- | The paths that lead from the current node to where the command runs,
    -- each from the nodes that the one before it leads to (@cd@ and @at@)
    moves :: [path],
    -- | What the label stands in, from the outside to the inside
    around :: [Around path]
  }
  deriving stock (Eq, Ord, Show, Functor, Foldable, Traversable)

data Around path
  = -- | A path that a @/@ joins with what follows
    After path
  | -- | @~@
    InReverse
  deriving stock (Eq, Ord, Show, Functor, Foldable, Traversable)

-- | Where the argument of a command starts that runs at the current node
atStart :: Here path
atStart = Here {moves = [], around = []}

-- | The path with this for the label
filled :: Here (Path' p) -> Path' p -> Path' p
filled h p = foldr wrap p h.around
  where
    wrap = \case
      After q -> (q ::/)
      InReverse -> Backwards'

-- | The path that a @/@ joins with the label, for tests without a graph
walked :: Here (Path' p) -> Path' p
walked h = case [p | After p <- h.around] of
  [] -> One
  p : ps -> foldl' (::/) p ps

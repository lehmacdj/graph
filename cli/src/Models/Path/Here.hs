-- | Where in a command line a label stands, for its completion: the nodes at
-- which the command runs, and the path that the label is in.
module Models.Path.Here where

import Data.Traversable (mapAccumL)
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

-- | The path that a walk has made when it comes to the label
walked :: Here (Path' p) -> Path' p
walked h = case [p | (False, After p) <- reversals h] of
  [] -> One
  p : ps -> foldl' (::/) p ps

-- | Whether the walk takes the edge of the label against its direction
isReversed :: Here path -> Bool
isReversed h = odd (length [() | InReverse <- h.around])

-- | Whether the path ends with the label's edge: in @~(a/b)@ the walk comes to
-- b first
isLast :: Here path -> Bool
isLast h = null [() | (True, After _) <- reversals h]

-- | What is around the label, each with whether it is in reverse
reversals :: Here path -> [(Bool, Around path)]
reversals h = snd (mapAccumL next False h.around)
  where
    next r = \case
      InReverse -> (not r, (r, InReverse))
      a -> (r, (r, a))

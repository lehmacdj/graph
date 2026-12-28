-- | Where in a command line a label stands, for its completion: the nodes at
-- which the command runs, and the path that the label is in.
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
  | -- | A path that an @&@ joins with what follows
    Beside path
  | -- | A group that isn't closed, or another place where the ends of the paths
    -- needn't meet
    InGroup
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
      Beside q -> (q ::&)
      InGroup -> id
      InReverse -> Backwards'

-- | The path that a @/@ joins with the label, for tests without a graph
walked :: Here (Path' p) -> Path' p
walked h = case [p | After p <- h.around] of
  [] -> One
  p : ps -> foldl' (::/) p ps

-- | Whether an @&@ joins the label with other paths
isBeside :: Here path -> Bool
isBeside h = or [True | Beside _ <- h.around]

-- | The same without them
alone :: Here path -> Here path
alone h = h {around = [a | a <- h.around, not (isBeside h {around = [a]})]}

-- | Whether what the path ends in has to be one node
meets :: Here path -> Bool
meets h = null [() | InGroup <- h.around]

-- | The same if the path may go on after the label, so that the label needn't end
-- where the others do
goingOn :: Here path -> Here path
goingOn h = h {around = InGroup : h.around}

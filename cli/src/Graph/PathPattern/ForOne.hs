-- | Paths that have to lead to one place, for commands that change the graph.
-- The constructor of 'ForOne' isn't exported, so that no command can have one
-- half of what refuses a skipped label ('needingOne') without the other: the
-- directives in the path, and the path itself.
module Graph.PathPattern.ForOne
  ( PathUse (..),
    ForOne,
    expandedForOne,
    resolvingOne,
    expandedPath,
  )
where

import Error.UserError
import Graph.Labels (Labels, OnePlace, needingOne)
import Models.Path.Simple (Path)
import MyPrelude

-- | What a path is expanded for: a query, a query that has to lead to one
-- place in a command that changes the graph ('needingOne'), the argument of a
-- @%targets(…)@ or a @%all(…)@, whichever is given (a query in which a @+@
-- cannot be made a @++@), or a command of the given name that creates what the
-- path describes.
data PathUse = Queried | QueriedForOne | InArgument Text | Built Text

-- | A path whose directives were expanded as 'QueriedForOne'
newtype ForOne = ForOne Path

-- | Expand a path, given how to do so for a use
expandedForOne :: (Functor f) => (PathUse -> f Path) -> f ForOne
expandedForOne expand = ForOne <$> expand QueriedForOne

-- | Resolve the path in this way
resolvingOne ::
  (Labels :> r, Error UserError :> r) =>
  OnePlace ->
  ForOne ->
  (Path -> Eff r a) ->
  Eff r a
resolvingOne place (ForOne p) resolve = needingOne place (resolve p)

-- | The path, to say something about it: 'resolvingOne' is what resolves it
expandedPath :: ForOne -> Path
expandedPath (ForOne p) = p

module MyPrelude.Function
  ( module MyPrelude.Function,
    module X,
  )
where

import ClassyPrelude hiding ((<&&>), (<||>))
import Control.Arrow as X ((>>>))

-- | natural transformation
type (~>) f g = forall x. f x -> g x

-- | Apply a function n times to a given value
-- implementation taken from protolude
applyN :: forall a. Int -> (a -> a) -> a -> a
applyN n f = foldr (.) id (replicate n f :: [a -> a])

infixr 3 <&&>

infixr 2 <||>

-- | Those of ClassyPrelude run the second action whatever the first one gives
(<&&>), (<||>) :: (Monad m) => m Bool -> m Bool -> m Bool
one <&&> other = one >>= \ok -> if ok then other else pure False
one <||> other = one >>= \ok -> if ok then pure True else other

-- | These stop at the first element that decides
anyM, allM :: (Monad m) => (a -> m Bool) -> [a] -> m Bool
anyM f = foldr ((<||>) . f) (pure False)
allM f = foldr ((<&&>) . f) (pure True)

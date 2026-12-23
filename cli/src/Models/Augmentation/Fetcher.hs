-- | What finds out something about many nodes at once: the augmentations of
-- nodes, and what is known of labels ("Models.Label"), which are nodes too.
module Models.Augmentation.Fetcher
  ( Fetcher,
    fetcher,
    perNode,
    fetchAll,
    fetchOne,
    (#|),
    (##),
    spec_fetcher,
  )
where

import Data.Map.Strict qualified as Map
import Models.Augmentation.Bundled
import Models.NID
import MyPrelude
import Utils.Testing

-- | Has a value for every node that it is asked about. Fetchers combine by
-- node, as an 'Applicative' or into a 'Bundled' ('#|').
newtype Fetcher m a = Fetcher (Set NID -> m (Map NID a))
  deriving stock (Functor)

instance (Applicative m) => Applicative (Fetcher m) where
  pure a = Fetcher (pure . Map.fromSet (const a))
  Fetcher f <*> Fetcher g =
    Fetcher \ns -> Map.intersectionWith ($) <$> f ns <*> g ns

-- | A fetcher from a function that may leave nodes out, which then have the
-- default
fetcher :: (Functor m) => a -> (Set NID -> m (Map NID a)) -> Fetcher m a
fetcher def f = Fetcher \ns ->
  f ns <&> \found -> Map.fromSet (\n -> findWithDefault def n found) ns

-- | A fetcher that asks about one node after another
perNode :: (Applicative m) => (NID -> m a) -> Fetcher m a
perNode f = Fetcher (sequenceA . Map.fromSet f)

-- | The value for each of the nodes
fetchAll :: Fetcher m a -> Set NID -> m (Map NID a)
fetchAll (Fetcher f) = f

fetchOne :: (Functor m) => Fetcher m a -> NID -> m a
fetchOne (Fetcher f) n = (Map.! n) <$> f (singletonSet n)

-- | Fetch two things, together
(#|) ::
  (Applicative m) => Fetcher m a -> Fetcher m b -> Fetcher m (Bundled '[a, b])
f #| g = (\a b -> a `insertA` bundled b) <$> f <*> g

infixr 5 #|

-- | Together with '#|' this combines more than two, e.g.
-- @fetchSomething ## fetchTags #| fetchTimestamps@
(##) ::
  (Applicative m) =>
  Fetcher m a -> Fetcher m (Bundled ts) -> Fetcher m (Bundled (a ': ts))
f ## g = insertA <$> f <*> g

infixr 5 ##

spec_fetcher :: Spec
spec_fetcher = do
  let numbers = map smallNID [1, 2, 3]
      even' = perNode \n -> Identity (n == smallNID 2)
      named = fetcher "" \_ -> Identity (mapFromList [(smallNID 1, "one" :: Text)])
  it "has the default for a node that it knows nothing of" do
    toList (runIdentity (fetchAll named (setFromList numbers)))
      `shouldBe` ["one", "", ""]
    runIdentity (fetchOne named (smallNID 3)) `shouldBe` ""
  it "combines by node" $
    runIdentity (fetchAll ((,) <$> named <*> even') (setFromList numbers))
      `shouldBe` mapFromList (zip numbers [("one", False), ("", True), ("", False)])
  it "combines into a bundle" do
    let bundle = runIdentity (fetchOne (pure 'x' ## named #| even') (smallNID 1))
    lookupA @Char bundle `shouldBe` 'x'
    lookupA @Text bundle `shouldBe` "one"
    lookupA @Bool bundle `shouldBe` False

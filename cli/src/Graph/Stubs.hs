-- | What merged nodes leave behind
-- (docs/storage-sync-next/commands-that-rearrange-facts.md, "Stubs"): a stub
-- is a node with an edge to the node that it was merged into, its survivor.
-- An id that names a stub means the survivor.
module Graph.Stubs
  ( Survivor (..),
    survivorOf,
    everySurvivor,
    severalSurvivors,
    meantBy,
    resolvingStubs,
    resolvingStubsWith,
    bareIds,
    spec_stubs,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Error.UserError
import Models.NID
import Models.Path.ParsedPath
import MyPrelude
import Utils.Parsing.Common (testRange)
import Utils.Testing

-- | Where the redirects from a node lead
data Survivor
  = -- | it is no stub
    NotMerged
  | MergedInto NID
  | -- | it was merged into several nodes (a fork), or the redirects lead in a
    -- circle, and the user has to say which node is meant
    NameOne (NonEmpty NID)
  deriving stock (Eq, Show)

-- | Follow the redirects from a node, given what each node redirects to
survivorOf :: (Monad m) => (NID -> m [NID]) -> NID -> m Survivor
survivorOf redirects start =
  redirects start >>= \case
    [] -> pure NotMerged
    next -> go [start] next
  where
    go seen = \case
      [n]
        | n `elem` seen -> pure (NameOne (n :| takeWhile (/= n) seen))
        | otherwise ->
            redirects n >>= \case
              [] -> pure (MergedInto n)
              next -> go (n : seen) next
      n : ns -> pure (NameOne (n :| ns))
      [] -> pure NotMerged

-- | Every node that the redirects from a node lead to, in however many steps
everySurvivor :: (Monad m) => (NID -> m [NID]) -> NID -> m (Set NID)
everySurvivor redirects start = go mempty [start]
  where
    go found = \case
      [] -> pure found
      n : rest -> do
        next <- filter (`notMember` found) <$> redirects n
        go (found <> setFromList next) (next <> rest)

severalSurvivors :: NID -> NonEmpty NID -> UserError
severalSurvivors n candidates =
  OtherError $
    tshow n
      <> " was merged into "
      <> intercalate " and " (map tshow (toList candidates))
      <> "; name one, or finish the merge with mg (merged-into-several)"

-- | The node that an id means, given where the redirects from it lead
meantBy :: NID -> Survivor -> Either UserError NID
meantBy n = \case
  NotMerged -> Right n
  MergedInto survivor -> Right survivor
  NameOne candidates -> Left (severalSurvivors n candidates)

-- | The path with the survivors of the stubs that are named in it, given how to
-- find one. Labels stay as they are: a stub as a label means itself.
resolvingStubs :: (Applicative m) => (NID -> m NID) -> ParsedPath -> m ParsedPath
resolvingStubs resolve = go
  where
    go = resolvingStubsWith directive resolve
    directive = \case
      Targets p -> Targets <$> go p
      AllOf p -> AllOf <$> go p
      Override settings p -> Override settings <$> go p
      d@(LocationFromHistory _) -> pure d
      d@(Splice _) -> pure d
      d@(HttpResource _) -> pure d

-- | 'resolvingStubs' for a path of any phase, given what to do with its
-- directives
resolvingStubsWith ::
  (Applicative m, Ord (NIDVal p)) =>
  (DirectiveVal p -> m (DirectiveVal p)) ->
  (NIDVal p -> m (NIDVal p)) ->
  Path' p ->
  m (Path' p)
resolvingStubsWith directive resolve = go
  where
    go = \case
      Absolute n -> Absolute <$> resolve n
      ExcludingNIDs ns -> ExcludingNIDs <$> traverseSetInOrder resolve ns
      Backwards' p -> Backwards' <$> go p
      l ::/ r -> (::/) <$> go l <*> go r
      Union k l r -> Union k <$> go l <*> go r
      DefaultUnion u l r -> DefaultUnion u <$> go l <*> go r
      l ::& r -> (::&) <$> go l <*> go r
      Directive range d -> Directive range <$> directive d
      p@One -> pure p
      p@Zero -> pure p
      p@Wild -> pure p
      p@(Literal _) -> pure p
      p@(RegexMatch _) -> pure p
      p@(Hole _) -> pure p

-- | The ids of a path that is nothing but ids: @\@a@, or @\@a + \@b@
bareIds :: ParsedPath -> Maybe (Set NID)
bareIds = \case
  Absolute n -> Just (singletonSet n)
  Union _ l r -> (<>) <$> bareIds l <*> bareIds r
  DefaultUnion () l r -> (<>) <$> bareIds l <*> bareIds r
  _ -> Nothing

spec_stubs :: Spec
spec_stubs = do
  let n = smallNID
      from edges start =
        runIdentity (survivorOf (redirects edges) (n start))
      redirects edges x = Identity [n b | (a, b) <- edges, n a == x]
  it "follows a chain to its end" do
    from [] 1 `shouldBe` NotMerged
    from [(3, 2), (2, 1)] 3 `shouldBe` MergedInto (n 1)
  it "lists the candidates at a fork and in a circle" do
    from [(4, 3), (3, 2), (3, 1)] 4 `shouldBe` NameOne (n 2 :| [n 1])
    from [(4, 3), (3, 2), (2, 3)] 4 `shouldBe` NameOne (n 3 :| [n 2])
  it "finds every node that the redirects lead to" $
    runIdentity (everySurvivor (redirects [(4, 3), (3, 2), (3, 1), (2, 3)]) (n 4))
      `shouldBe` setFromList [n 1, n 2, n 3]
  it "resolves ids in directives too, but no labels" $
    runIdentity (resolvingStubs (const (Identity (n 1))) (inTargets 2 :/ Absolute (n 3)))
      `shouldBe` (inTargets 1 :/ Absolute (n 1))
  where
    inTargets k =
      Directive testRange (Targets (Absolute (smallNID k) :/ Literal (ById Nothing (smallNID 2))))

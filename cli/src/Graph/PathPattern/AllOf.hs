-- | Expanding @%all(q)@ (docs/path-language.md, 2.11): the fork of every
-- match of @q@ from the node the walk is at.
--
-- A @%all(q)@ is copied by the product rule as a step is, and each copy is
-- expanded for the walk it stands in: to a @++@, over the nodes @N@ that
-- the walk so far ends at, of @\@N/(r1 & r2 & …)@ with the matches of @q@
-- from @N@ as routes with every node written. At the start of a path there
-- is no walk so far, and it is the fork of the matches from there.
--
-- So that each copy has one walk before it, the path is rewritten where a
-- fork (or a union with a fork in a side) is followed by a @%all@: what
-- follows is written after each conjunct (after each side), where the
-- product rule says that means the same, and the path is refused where
-- it does not. A path without @%all@ is returned as it is. What this makes
-- is then the path as typed for everything after it: the places of its
-- parts are those of the rewritten path.
module Graph.PathPattern.AllOf
  ( AllOfContext (..),
    expandAllOf,
    hasAllOf,
    spec_expandAllOf,
  )
where

import Data.List.NonEmpty qualified as NE
import Models.Label
import Models.NID
import Models.Node (Direction (..))
import Models.Path.Parse (parsePath)
import Models.Path.ParsedPath
import Models.PathPattern.Match (ConcreteHop (..), ConcreteRoute (..))
import MyPrelude
import Utils.Testing

-- | What expanding needs of the graph and the command.
data AllOfContext m = AllOfContext
  { -- | the nodes that a path without @%all@ ends at as a query from the
    -- start of the path that is expanded
    ends :: ParsedPath -> m (Set NID),
    -- | the routes of the matches of the argument of a @%all@, as a query:
    -- from the start of the path, or of a walk that is at a node (where a
    -- written node is a test, as anywhere after the start of a path)
    matches :: Maybe NID -> ParsedPath -> m [ConcreteRoute],
    -- | the node that a path starts at
    current :: NID,
    -- | fail with why a path is not expanded
    refuse :: Text -> m Void,
    -- | note a @%all@ that matched nothing, and so became @%never@
    noteEmpty :: SourceRange -> ParsedPath -> m ()
  }

-- | The parts right inside a part of a path, not those of the argument of
-- a @%targets@ or a @%all@, which is a query of its own.
parts :: ParsedPath -> [ParsedPath]
parts = \case
  Backwards p -> [p]
  l :/ r -> [l, r]
  l :& r -> [l, r]
  Union _ l r -> [l, r]
  DefaultUnion () l r -> [l, r]
  Directive _ (Override _ p) -> [p]
  _ -> []

anywhere :: (ParsedPath -> Bool) -> ParsedPath -> Bool
anywhere ok p = ok p || any (anywhere ok) (parts p)

-- | Whether a path has a @%all@ to expand here (one in the argument of a
-- @%targets@ is expanded with that argument).
hasAllOf :: ParsedPath -> Bool
hasAllOf = anywhere \case
  Directive _ (AllOf _) -> True
  _ -> False

-- | Whether a path has several walks: a fork, or a @%all@, which becomes
-- one.
forks :: ParsedPath -> Bool
forks = anywhere \case
  _ :& _ -> True
  Directive _ (AllOf _) -> True
  _ -> False

writtenFork :: ParsedPath -> Bool
writtenFork = anywhere \case
  _ :& _ -> True
  _ -> False

-- | An @\@@ or a @!{…}@: a join that is a node of its own in each copy.
unnamedJoin :: ParsedPath -> Bool
unnamedJoin = anywhere \case
  One -> True
  ExcludingNIDs _ -> True
  _ -> False

-- | Whether a path has a union that chooses once for the whole path, given
-- what a @+@ is where it stands: a @++@, or a @+@ that is one (a
-- @%targets@ becomes a @+@).
sharedUnion :: UnionKind -> ParsedPath -> Bool
sharedUnion plus p = case p of
  Union Shared _ _ -> True
  DefaultUnion () _ _ | plus == Shared -> True
  Directive _ (Targets _) | plus == Shared -> True
  Directive _ (Override settings q) -> sharedUnion (fromMaybe plus settings.plus) q
  _ -> any (sharedUnion plus) (parts p)

-- | Whether what follows begins with a join of the chain: a node test.
beginsWithJoin :: [ParsedPath] -> Bool
beginsWithJoin = \case
  [] -> False
  r : _ -> case first r of
    One -> True
    Absolute _ -> True
    ExcludingNIDs _ -> True
    Directive _ (LocationFromHistory _) -> True
    Directive _ (HttpResource _) -> True
    _ -> False
  where
    first = \case
      l :/ _ -> first l
      p -> p

conjuncts :: ParsedPath -> NonEmpty ParsedPath
conjuncts = \case
  l :& r -> conjuncts l <> conjuncts r
  p -> p :| []

-- | A route as a path with every node written: from the node a walk is at
-- (the second argument says so), or from its root.
routePath :: NID -> Bool -> ConcreteRoute -> ParsedPath
routePath current midWalk route =
  case (root, concatMap hop route.hops) of
    (Nothing, []) -> One
    (Nothing, s : steps) -> foldl' (:/) s steps
    (Just r, steps) -> foldl' (:/) r steps
  where
    root
      | midWalk || route.root == current = Nothing
      | otherwise = Just (Absolute route.root)
    hop h =
      [ case h.direction of
          Out -> Literal (labelAsTyped h.label)
          In -> Backwards (Literal (labelAsTyped h.label)),
        Absolute h.target
      ]

-- | Expand the @%all@ of a path, for a command that reads a @+@ as the
-- given kind of union. The path starts at the current node, or continues a
-- walk that is at the given node.
expandAllOf ::
  forall m.
  (Monad m) =>
  AllOfContext m ->
  UnionKind ->
  Maybe NID ->
  ParsedPath ->
  m ParsedPath
expandAllOf ctx plus0 start p0 = expand plus0 walkSoFar p0 []
  where
    -- the walk before a part of the path, from the walk before it inside
    -- of what is being expanded (none: it stands at the start of that)
    walkSoFar :: Maybe ParsedPath -> Maybe ParsedPath
    walkSoFar inner = case (Absolute <$> start, inner) of
      (Just s, Just i) -> Just (s :/ i)
      (s, i) -> s <|> i

    -- A part of the path with what follows it in its chain, given how a +
    -- is read and how to make the walk so far of the walk before a part
    -- inside it.
    expand ::
      UnionKind ->
      (Maybe ParsedPath -> Maybe ParsedPath) ->
      ParsedPath ->
      [ParsedPath] ->
      m ParsedPath
    expand plus wrap p rest
      | not (hasAllOf p || followed) = pure (foldl' (:/) p rest)
      | otherwise = case p of
          l :/ r -> expand plus wrap l (r : rest)
          _ :& _
            | not followed || beginsWithJoin rest ->
                andThen . conjoin =<< traverse (\c -> expand plus wrap c []) (conjuncts p)
            | otherwise -> do
                checkCopying p
                conjoin <$> traverse (\c -> expand plus wrap c rest) (conjuncts p)
          Union k l r -> union (Union k) k l r
          DefaultUnion () l r -> union (DefaultUnion ()) plus l r
          Directive range (AllOf q) -> do
            x <- allOf range q (wrap Nothing)
            expand plus wrap x rest
          Directive range (Override settings q) -> do
            when (followed && forks q) (cannotFollow "an %override(…) with a fork in it")
            q' <-
              expand
                (fromMaybe plus settings.plus)
                (wrap . fmap (Directive range . Override settings))
                q
                []
            andThen (Directive range (Override settings q'))
          Backwards q
            | hasAllOf q ->
                refused $
                  "A %all(…) cannot stand under a ~: write the ~ on the"
                    <> " steps before it and inside of it instead."
                    <> " (AllUnderReversal)"
            | followed && forks q -> cannotFollow "a ~ of a fork"
            | otherwise -> andThen p
          _ -> andThen p
      where
        followed = any hasAllOf rest
        -- what follows, after a part that is one walk
        andThen u = case rest of
          [] -> pure u
          r : rest' ->
            (u :/) <$> expand plus (\inner -> wrap (Just (maybe u (u :/) inner))) r rest'
        union mk kind l r
          | not followed || not (forks l || forks r) =
              andThen =<< (mk <$> expand plus wrap l [] <*> expand plus wrap r [])
          | kind == Shared || not (any writtenFork rest) =
              mk <$> expand plus wrap l rest <*> expand plus wrap r rest
          | otherwise =
              cannotFollow "a | union with a fork in a side, with another fork after it"
        -- (A & B)/C is A/C & B/C, with a %all of C read as a step, only if
        -- C has no join of the chain and no ++, and no join of A or B is
        -- copied by a fork of C (docs/path-language.md, 4.7)
        checkCopying fork
          | any unnamedJoin rest =
              cannotFollow "a fork, with an @ or !{…} between the two"
          | any (sharedUnion plus) rest =
              cannotFollow "a fork, with a ++ union (or a + that is one) between or after the two"
          | unnamedJoin fork && any writtenFork rest =
              cannotFollow "a fork with an @ or !{…} in it, with another fork after it"
          | otherwise = pure ()
        cannotFollow :: forall a. Text -> m a
        cannotFollow what =
          refused $
            "A %all(…) is expanded for each walk that comes to it, and"
              <> " here it follows "
              <> what
              <> ", where the walks cannot be told apart by writing what"
              <> " follows after each of them. Write the %all(…) once for"
              <> " each walk: after each conjunct of the fork, or after"
              <> " each side of the union. (AllAfterFork)"

    refused :: forall a. Text -> m a
    refused = fmap absurd . ctx.refuse

    conjoin :: NonEmpty ParsedPath -> ParsedPath
    conjoin (c :| cs) = foldl' (:&) c cs

    -- what a %all becomes, given the walk before it
    allOf :: SourceRange -> ParsedPath -> Maybe ParsedPath -> m ParsedPath
    allOf range q before = do
      sides <- case before of
        Nothing -> do
          routes <- ctx.matches start q
          pure [conjoin rs | Just rs <- [NE.nonEmpty (map (routePath ctx.current (isJust start)) routes)]]
        Just walk -> do
          nodes <- ctx.ends walk
          for (toList nodes) (\n -> (n,) <$> ctx.matches (Just n) q) <&> \found ->
            [ Absolute n :/ conjoin rs
            | (n, routes) <- found,
              Just rs <- [NE.nonEmpty (map (routePath ctx.current True) routes)]
            ]
      case sides of
        [] -> Zero <$ ctx.noteEmpty range q
        s : more -> pure (foldl' (Union Shared) s more)

spec_expandAllOf :: Spec
spec_expandAllOf = describe "expandAllOf" do
  -- a graph by what each walk ends at and what each node has below it;
  -- the paths are written with the grouping that expanding gives them
  let n = smallNID
      parsed t = either (error . show) id (parsePath t)
      route labels = ConcreteRoute (n 0) [ConcreteHop Out (textLabel l) t | (l, t) <- labels]
      children :: Map NID [(Text, NID)]
      children =
        mapFromList
          [ (n 1, [("x", n 3), ("y", n 4)]),
            (n 2, [("z", n 5)]),
            (n 3, [("k", n 6)])
          ]
      endsOf :: [(ParsedPath, [NID])]
      endsOf =
        [ (parsed "a", [n 1]),
          (parsed "b", [n 2]),
          (parsed "c", [n 1, n 2]),
          (parsed "(a & b)/@", []),
          (parsed "a/(@000000000001/(x/(@000000000003/m)))", [n 3]),
          (parsed "a/(@000000000001/(y/(@000000000004/m)))", [n 4])
        ]
      ctx :: AllOfContext (Either Text)
      ctx =
        AllOfContext
          { ends = \p ->
              maybe (Left ("no ends given for " <> tshow p)) (Right . setFromList) $
                lookup p endsOf,
            matches = \at _ ->
              Right [route [hop] | hop <- maybe [("s", n 7)] (\m -> findWithDefault [] m children) at],
            current = n 0,
            refuse = Left,
            noteEmpty = \_ _ -> Right ()
          }
      expanded = expandAllOf ctx Shared Nothing . parsed
      becomes t expected = expanded t `shouldBe` Right (parsed expected)
  it "leaves a path without %all as it is" do
    for_ ["(a & b)/c/@/(d + e)", "~(a & b)/%targets(x/%all(*))"] \t -> t `becomes` t
  it "is the fork of the matches at the start of a path" do
    "%all(*)/t" `becomes` "s/@000000000007/t"
  it "pins the node the walk is at, and chooses among several" do
    "a/%all(*)" `becomes` "a/(@000000000001/(x/@000000000003 & y/@000000000004))"
    "c/%all(*)"
      `becomes` "c/(@000000000001/(x/@000000000003 & y/@000000000004) ++ @000000000002/(z/@000000000005))"
  it "expands for each walk of a fork before it" do
    "(a & b)/%all(*)"
      `becomes` "a/(@000000000001/(x/@000000000003 & y/@000000000004)) & b/(@000000000002/(z/@000000000005))"
  it "expands a second %all for each walk of the first" do
    "a/%all(*)/m/%all(*)"
      `becomes` "a/(@000000000001/(x/(@000000000003/(m/(@000000000003/(k/@000000000006)))) & y/(@000000000004/(m/%never))))"
  it "becomes %never where nothing matches" do
    "(a & b)/@/%all(*)" `becomes` "(a & b)/(@/%never)"
  it "refuses where the walks before it cannot be written apart" do
    for_
      [ "(a & b)/c/@/%all(*)",
        "(a & b)/(c + d)/%all(*)",
        "(a/@ & b)/(c & d)/%all(*)",
        "(a & b | c)/(d & e)/%all(*)",
        "~(a & b)/%all(*)",
        "%override({plus = relational}, a & b)/%all(*)"
      ]
      \t -> expanded t `shouldSatisfy` either (isInfixOf "(AllAfterFork)") (const False)
    expanded "~(a/%all(*))" `shouldSatisfy` either (isInfixOf "(AllUnderReversal)") (const False)

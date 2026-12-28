-- | Expanding @%all(q)@ (docs/path-language.md, 2.11): the fork of every
-- match of @q@ from the node the walk is at.
--
-- A @%all(q)@ is copied by the product rule as a step is, and each copy is
-- expanded for the walk it stands in. That is how it is done: each
-- @%all(q)@ of the path as typed is made a step with a label of its own
-- ('markAllOf'), and the compiler writes the path apart
-- ('alternativesApart'): a path without unions for each alternative, in which
-- every step that is written is one copy. What is written before a copy
-- there is the walk it stands in, and the copy becomes a @++@, over the
-- nodes @N@ that walk ends at, of @\@N/(r1 & r2 & …)@ with the matches of
-- @q@ from @N@ as routes with every node written. At the start of a path
-- there is no walk before it, and it is the fork of the matches from
-- there.
--
-- What follows a copy that was expanded continues every route of the fork
-- it became, so a @%all@ further along that walk has a copy for each of
-- them. It is left a step, and the path is written apart again with the
-- forks in it, until no @%all@ is left.
module Graph.PathPattern.AllOf
  ( AllOfContext (..),
    AllOfMarks,
    markAllOf,
    anyMarked,
    unmarked,
    expandAllOf,
    spec_expandAllOf,
  )
where

import Control.Monad.State.Strict qualified as S
import Data.List.NonEmpty qualified as NE
import Models.Label
import Models.NID
import Models.Node (Direction (..))
import Models.Path.Parse (parsePath)
import Models.Path.ParsedPath (ParsedPath)
import Models.Path.Simple
import Models.PathPattern.Compile (alternativesApart)
import Models.PathPattern.Match (ConcreteHop (..), ConcreteRoute (..))
import Models.PathPattern.Suggest (renderSurfacePath)
import MyPrelude hiding (at, left)
import Utils.Testing hiding (conjoin)

-- | The @%all(q)@ of a path by the label of the step that stands for it:
-- where it was written, and @q@.
type AllOfMarks = Map Text (SourceRange, ParsedPath)

-- | The label that the step of a @%all(q)@ gets where it stands right after
-- an @\@@ that starts its walk and that is not written
-- ('alternativesApart').
afterStart :: Text -> Text
afterStart = ("\0@" <>)

-- | A path with each @%all(q)@ made a step with a label that no step
-- written in the path has (not in an argument of a directive either), and
-- what each of those labels stands for. A @%all@ in the argument of a
-- @%targets@ or of another @%all@ is left: it is expanded with that
-- argument, which is a query of its own.
markAllOf :: ParsedPath -> (ParsedPath, AllOfMarks)
markAllOf p0 = S.runState (go p0) mempty
  where
    go :: ParsedPath -> S.State AllOfMarks ParsedPath
    go = \case
      Directive range (AllOf q) -> S.state \marks ->
        let label = fresh ("\0all " <> tshow (length marks))
         in (Literal (ByText label), insertMap label (range, q) marks)
      Directive range (Override settings q) ->
        Directive range . Override settings <$> go q
      Backwards' q -> Backwards' <$> go q
      l ::/ r -> (::/) <$> go l <*> go r
      l ::& r -> (::&) <$> go l <*> go r
      Union k l r -> Union k <$> go l <*> go r
      DefaultUnion () l r -> DefaultUnion () <$> go l <*> go r
      p -> pure p
    -- a label that is written is made longer until it is not
    fresh label
      | any (`member` written) [label, afterStart label] = fresh (label <> "\0")
      | otherwise = label
    written :: Set Text
    written = labels p0
    labels = \case
      Literal (ByText t) -> singletonSet t
      -- quoted with its text, which 'unmarked' looks for
      Literal (ById t _) -> setFromList (toList t)
      Directive _ (AllOf q) -> labels q
      Directive _ (Targets q) -> labels q
      Directive _ (Override _ q) -> labels q
      Backwards' q -> labels q
      l ::/ r -> labels l <> labels r
      l ::& r -> labels l <> labels r
      Union _ l r -> labels l <> labels r
      DefaultUnion () l r -> labels l <> labels r
      _ -> mempty

-- | Whether a path has a marked step.
anyMarked :: AllOfMarks -> Path -> Bool
anyMarked marks = go
  where
    go = \case
      Backwards q -> go q
      l :/ r -> go l || go r
      l :& r -> go l || go r
      Union _ l r -> go l || go r
      Literal (ByText label) -> label `member` marks
      _ -> False

-- | A message that quotes a path with marked steps, with each of them as
-- the @%all(q)@ it stands for.
unmarked :: AllOfMarks -> Text -> Text
unmarked marks message =
  foldl'
    ( \said (label, (_, q)) ->
        replaceSeq
          (renderSurfacePath (Literal (ByText label)))
          ("%all(" <> tshow q <> ")")
          said
    )
    message
    (mapToList marks)

-- | What expanding needs of the graph and the command.
data AllOfContext m = AllOfContext
  { -- | the nodes that a path ends at as a query from the current node
    ends :: Path -> m (Set NID),
    -- | the routes of the matches of the argument of a @%all@, as a query:
    -- from the current node, or of a walk that is at a node (where a
    -- written node is a test, as anywhere after the start of a path)
    matches :: Maybe NID -> ParsedPath -> m [ConcreteRoute],
    -- | the node that a path starts at
    current :: NID,
    -- | fail if a path with marked steps is one that is not compiled: one
    -- that a command which creates finds too large
    admit :: Path -> m (),
    -- | fail with why a path is not expanded
    refuse :: Text -> m Void,
    -- | what is noted, for the error of a command that fails, of the @%all@
    -- that matched nothing, and so became @%never@, in a path of which
    -- that left nothing; for a path of which something is left, none
    noteEmpty :: [(SourceRange, ParsedPath)] -> m ()
  }

-- | Expanding, with what each @%all@ (by the label of its step) became
-- after each walk it has been expanded for (none at the start of a path):
-- the same walk is written in many alternatives of a path with unions.
type Expanding m = S.StateT (Map (Text, Maybe Path) Path) m

-- | The walk before a part of a path that is written apart: none, the
-- path that is written before it, or one in which a @%all@ was expanded
-- just now, whose routes are not written apart yet.
data Before = AtStart | After Path | AfterExpanded

-- | A route as a path with every node written: from the node a walk is at
-- (the second argument says so), or from its root.
routePath :: NID -> Bool -> ConcreteRoute -> Path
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
          Out -> Literal (typedLabel h.label)
          In -> Backwards (Literal (typedLabel h.label)),
        Absolute h.target
      ]

-- | Expand the marked steps of a path whose other directives are
-- expanded: the path with every @%all@ expanded, which has a @++@ of the
-- alternatives written apart where a @%all@ had more than one walk
-- before it.
--
-- An alternative in which a copy of a @%all@ matched nothing is @%never@.
-- It is noted ('noteEmpty') only if every alternative of the path came to
-- that: then the @%all@ is why the path matches and creates nothing, and
-- otherwise what the command does or fails with is about the alternatives
-- that are left.
expandAllOf ::
  forall m. (Monad m) => AllOfContext m -> AllOfMarks -> Path -> m Path
expandAllOf ctx marks p0 = do
  (expanded, left, empties) <- S.evalStateT (rounds (length marks) p0) mempty
  ctx.noteEmpty (if left then [] else ordNub empties)
  pure expanded
  where
    -- The path expanded, whether an alternative of it is left in which
    -- every copy matched, and the %all that matched nothing in the others.
    -- Each time round, the walks with the most %all on them have one
    -- fewer (the first of each walk is expanded, and a walk whose first
    -- is left for later continues one that had one more), and no walk
    -- has more than are written: so the first argument, how many times
    -- more this may be done, is never used up.
    rounds :: Int -> Path -> Expanding m (Path, Bool, [(SourceRange, ParsedPath)])
    rounds more p
      | not (anyMarked steps p) = pure (p, True, [])
      | more <= 0 =
          lift . refused $
            "The %all(…) of this path were not all expanded after as many"
              <> " rounds as it has %all(…); this is a bug in ge."
              <> " (AllNotExpanded)"
      | otherwise = do
          lift (ctx.admit p)
          apart <- lift (maybe notWritten pure (alternativesApart toldApart p))
          results <- for apart \walks ->
            S.runStateT (fst <$> expand AtStart walks) []
          let dead = [sealed q | (q, _ : _) <- results]
              empties = concatMap snd results
          (live, left, later) <- case [q | (q, []) <- results] of
            [] -> pure ([], False, [])
            q : qs ->
              rounds (more - 1) (unionOf (q :| qs)) <&> \(q', left', later') ->
                ([q'], left', later')
          pure (maybe Zero unionOf (NE.nonEmpty (live <> dead)), left, empties <> later)

    -- The ++ of some paths, grouped so that none is deep inside it: a
    -- path has as many alternatives as the unions before its %all give
    -- it, and what reads a path goes down into it.
    unionOf :: NonEmpty Path -> Path
    unionOf = \case
      q :| [] -> q
      qs ->
        let (l, r) = splitAt (length qs `div` 2) (toList qs)
         in maybe Zero unionOf (NE.nonEmpty l) :++ maybe Zero unionOf (NE.nonEmpty r)

    -- an alternative that is %never, with nothing left in it to expand
    sealed :: Path -> Path
    sealed = \case
      Backwards q -> Backwards (sealed q)
      l :/ r -> sealed l :/ sealed r
      l :& r -> sealed l :& sealed r
      Union k l r -> Union k (sealed l) (sealed r)
      q
        | isJust (marked q) -> Zero
        | otherwise -> q

    marked :: Path -> Maybe (Text, (SourceRange, ParsedPath))
    marked = \case
      Literal (ByText label) -> (label,) <$> lookup label steps
      _ -> Nothing

    -- the marked steps also with the label for after a starting @
    steps :: AllOfMarks
    steps = marks <> mapFromList [(afterStart label, q) | (label, q) <- mapToList marks]

    toldApart :: TypedLabel -> TypedLabel
    toldApart = \case
      ByText label | label `member` marks -> ByText (afterStart label)
      label -> label

    -- A part of a path that is written apart, with the first %all of each
    -- of its walks expanded, and the walk before what follows it. The
    -- compiler has pushed every ~ down to the steps.
    expand ::
      Before ->
      Path ->
      S.StateT [(SourceRange, ParsedPath)] (Expanding m) (Path, Before)
    expand before = \case
      l :/ r -> do
        (l', between) <- expand before l
        first (l' :/) <$> expand between r
      l :& r -> do
        (l', afterL) <- expand before l
        (r', afterR) <- expand before r
        pure . (l' :& r',) $ case (afterL, afterR) of
          (AfterExpanded, _) -> AfterExpanded
          (_, AfterExpanded) -> AfterExpanded
          _ -> before `then'` (l :& r)
      Backwards q
        | isJust (marked q) ->
            lift . lift . refused $
              "A %all(…) cannot stand under a ~: write the ~ on the"
                <> " steps before it and inside of it instead."
                <> " (AllUnderReversal)"
      q | Just (label, (range, argument)) <- marked q -> do
        let copy walk = do
              known <- lift (S.gets (lookup (label, walk)))
              became <- case known of
                Just became -> pure became
                Nothing -> do
                  became <- lift (lift (allOf argument walk))
                  became <$ lift (S.modify (insertMap (label, walk) became))
              when (became == Zero) (S.modify ((range, argument) :))
              pure (became, AfterExpanded)
        case before of
          AfterExpanded -> pure (q, AfterExpanded)
          AtStart
            | label `member` marks -> copy Nothing
            | otherwise -> copy (Just One)
          After walk -> copy (Just walk)
      q -> pure (q, before `then'` q)

    then' :: Before -> Path -> Before
    then' before q = case before of
      AtStart -> After q
      After walk -> After (walk :/ q)
      AfterExpanded -> AfterExpanded

    refused :: forall a. Text -> m a
    refused = fmap absurd . ctx.refuse

    notWritten :: forall a. m a
    notWritten =
      refused $
        "A %all(…) is expanded for each walk that comes to it, and no"
          <> " path without unions was found for an alternative of this"
          <> " path, to tell its walks apart by: a | union in it has a"
          <> " side with an @ or !{…}, and walks that take different"
          <> " sides of it share a step. Write ++ for that union, or"
          <> " write the %all(…) inside each of its sides. (AllNotWrittenApart)"

    conjoin :: NonEmpty Path -> Path
    conjoin (c :| cs) = foldl' (:&) c cs

    -- what a %all becomes, given the walk before it: %never if it
    -- matches nothing
    allOf :: ParsedPath -> Maybe Path -> m Path
    allOf q before = do
      sides <- case before of
        Nothing -> do
          routes <- found =<< ctx.matches Nothing q
          pure
            [ conjoin rs
            | Just rs <- [NE.nonEmpty (map (routePath ctx.current False) routes)]
            ]
        Just walk -> do
          nodes <- ctx.ends walk
          for (toList nodes) (\n -> (n,) <$> (found =<< ctx.matches (Just n) q)) <&> \matched ->
            [ Absolute n :/ conjoin rs
            | (n, routes) <- matched,
              Just rs <- [NE.nonEmpty (map (routePath ctx.current True) routes)]
            ]
      pure case sides of
        [] -> Zero
        s : more -> foldl' (:++) s more

    -- as a listing has them, which is the same in every store: the ids of
    -- labels are random in one whose labels are nodes
    listed route = [(listingOrder h.label, h.target) | h <- route.hops]

    -- The routes in order, unless a step of one has the label of a marked step:
    -- written into the path it would be taken for a %all.
    found :: [ConcreteRoute] -> m [ConcreteRoute]
    found routes =
      case [t | r <- routes, h <- r.hops, ByText t <- [typedLabel h.label], t `member` steps] of
        [] -> pure (sortOn listed routes)
        label : _ ->
          refused $
            "A %all(…) of this path matched an edge with the label "
              <> renderSurfacePath (Literal (ByText label))
              <> ", which ge uses for itself while it expands a %all(…)."
              <> " Rename that edge, or write the path without %all(…)."
              <> " (AllLabelClash)"

spec_expandAllOf :: Spec
spec_expandAllOf = describe "expandAllOf" do
  -- a graph by what each walk ends at and what each node has below it;
  -- the paths are written with the grouping that expanding gives them
  let n = smallNID
      parsed t = either (error . show) id (parsePath t)
      path t =
        fromMaybe (error ("not a path without + or directives: " <> unpack t)) $
          handleDirectivesWith Nothing (\_ _ -> Nothing) (parsed t)
      route labels = ConcreteRoute (n 0) [ConcreteHop Out (textLabel l) t | (l, t) <- labels]
      children :: Map NID [(Text, NID)]
      children =
        mapFromList
          [ (n 0, [("s", n 7)]),
            (n 1, [("x", n 3), ("y", n 4)]),
            (n 2, [("z", n 5)]),
            (n 3, [("k", n 6)])
          ]
      endsOf :: [(Path, [NID])]
      endsOf =
        [ (path "@", [n 0]),
          (path "a", [n 1]),
          (path "b", [n 2]),
          (path "c", [n 1, n 2]),
          (path "(a & b)/@", []),
          (path "(a/c & b/c)/@", [n 2]),
          (path "a/c", [n 1]),
          (path "a/d", [n 2]),
          (path "b/c", []),
          (path "b/d", [n 2]),
          (path "a/@000000000001/x/@000000000003/m", [n 3]),
          (path "a/@000000000001/y/@000000000004/m", [n 4])
        ]
      -- with the %all that were noted
      ctx :: AllOfContext (S.StateT [Text] (Either Text))
      ctx =
        AllOfContext
          { ends = \p ->
              lift . maybe (Left ("no ends given for " <> renderSurfacePath p)) (Right . setFromList) $
                lookup p endsOf,
            matches = \at q ->
              pure
                [ route [hop]
                | q /= parsed "zz",
                  hop <- maybe [("s", n 7)] (\m -> findWithDefault [] m children) at
                ],
            current = n 0,
            admit = \_ -> pure (),
            refuse = lift . Left,
            noteEmpty = traverse_ \(_, q) -> S.modify (tshow q :)
          }
      run t =
        let (p, marks) = markAllOf (parsed t)
         in maybe (Left "a + or another directive") Right (handleDirectivesWith Nothing (\_ _ -> Nothing) p)
              >>= \p' -> S.runStateT (expandAllOf ctx marks p') []
      expanded = fmap fst . run
      noted = fmap snd . run
      becomes t expected = (renderSurfacePath <$> expanded t) `shouldBe` Right expected
  it "leaves a path without %all as it is" do
    for_ ["(a & b)/c/@/(d | e)", "~(a & b)/c"] \t ->
      expanded t `shouldBe` Right (path t)
  it "is the fork of the matches at the start of a path" do
    "%all(*)/t" `becomes` "s/@000000000007/t"
  it "pins the node the walk is at, and chooses among several" do
    "a/%all(*)" `becomes` "a/(@000000000001/(x/@000000000003 & y/@000000000004))"
    "c/%all(*)"
      `becomes` "c/(@000000000001/(x/@000000000003 & y/@000000000004) ++ @000000000002/(z/@000000000005))"
  it "has the matches in the order of a listing, whatever ids the labels have" do
    let label i t = Label (n i) (PlainLabel (singletonSet (LabelText t)))
        found =
          [ ConcreteRoute (n 0) [ConcreteHop Out (label i t) (n 7)]
          | (i, t) <- [(1, "z"), (2, "x"), (3, "y")]
          ]
        (_, marks) = markAllOf (parsed "%all(*)")
        step = foldr (\l _ -> Literal (ByText l)) Zero (keys marks)
        steps = \case
          l :& r -> steps l <> steps r
          Literal (ById t _) :/ _ -> toList t
          _ -> []
    fmap (steps . fst) (S.runStateT (expandAllOf ctx {matches = \_ _ -> pure found} marks step) [])
      `shouldBe` Right ["x", "y", "z"]
  it "expands for each walk of a fork before it" do
    "(a & b)/%all(*)"
      `becomes` "a/(@000000000001/(x/@000000000003 & y/@000000000004)) & b/(@000000000002/(z/@000000000005))"
    "(a & b)/(c & d)/%all(*)"
      `becomes` "a/c/(@000000000001/(x/@000000000003 & y/@000000000004)) & a/d/(@000000000002/(z/@000000000005)) & b/c/%never & b/d/(@000000000002/(z/@000000000005))"
  it "expands for the node where the walks of a fork meet" do
    "(a & b)/@/%all(*)" `becomes` "(a & b)/@/%never"
    "(a & b)/c/@/%all(*)" `becomes` "(a/c & b/c)/@/(@000000000002/(z/@000000000005))"
  it "expands for each side of a union before it, as an alternative of its own" do
    "(a | b)/%all(*)"
      `becomes` "a/(@000000000001/(x/@000000000003 & y/@000000000004)) ++ b/(@000000000002/(z/@000000000005))"
  it "expands for the node a path starts at after an @, written or not" do
    "@/%all(*)" `becomes` "@/(@000000000000/(s/@000000000007))"
    -- the alternative with @ before the %all is written without it
    (isInfixOf "(@000000000000/(s/@000000000007) & " . renderSurfacePath <$> expanded "(@ | a)/((%all(*) & y)/@ & d)")
      `shouldBe` Right True
  it "expands a second %all for each walk of the first" do
    "a/%all(*)/m/%all(*)"
      `becomes` "a/@000000000001/(x/@000000000003/m/(@000000000003/(k/@000000000006)) & y/@000000000004/m/%never)"
  it "notes a %all that matched nothing only if nothing of the path is left" do
    -- the walk b/c ends nowhere
    noted "b/c/%all(*)" `shouldBe` Right ["*"]
    noted "a/%all(zz)" `shouldBe` Right ["\"zz\""]
    noted "(a & b)/(c & d)/%all(*)" `shouldBe` Right ["*"]
    noted "a/%all(*)/m/%all(*)" `shouldBe` Right ["*"]
    noted "(a | b/c)/%all(*)" `shouldBe` Right []
    noted "a/%all(*) ++ a/%all(zz)" `shouldBe` Right []
    "(a | b/c)/%all(*)"
      `becomes` "a/(@000000000001/(x/@000000000003 & y/@000000000004)) ++ b/c/%never"
    "a/%all(zz)/m/%all(*)" `becomes` "a/%never/m/%never"
  it "takes no label that is written for a marked step" do
    let (p, marks) = markAllOf (parsed "\"\\0all 0\"/%all(*)")
    keys marks `shouldBe` ["\0all 0\0"]
    (unmarked marks . renderSurfacePath <$> handleDirectivesWith Nothing (\_ _ -> Nothing) p)
      `shouldBe` Just "\"\\0all 0\"/%all(*)"
  it "refuses a %all under a ~" do
    expanded "~(a/%all(*))" `shouldSatisfy` either (isInfixOf "(AllUnderReversal)") (const False)
  it "refuses where an alternative is no path without unions" do
    expanded "(x/@ | s)/((c & y)/@/e & d)/%all(*)"
      `shouldSatisfy` either (isInfixOf "(AllNotWrittenApart)") (const False)
  it "quotes a marked step as the %all it stands for" do
    let (p, marks) = markAllOf (parsed "a/%all(b/*) & %all(*)")
    (unmarked marks . renderSurfacePath <$> handleDirectivesWith Nothing (\_ _ -> Nothing) p)
      `shouldBe` Just "a/%all(\"b\" / *) & %all(*)"

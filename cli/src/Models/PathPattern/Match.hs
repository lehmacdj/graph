{-# LANGUAGE MultiWayIf #-}

-- | Pure matching of route patterns (docs/path-route-ir.md, Resolution).
--
-- Matching is a homomorphism: distinct variables may bind the same node. The
-- pattern is split at bound vertices ('Current' and 'Fixed') into
-- independent components; the witnesses of a pattern are the product of the
-- per-component solutions, which is stored rather than expanded.
--
-- 'loadPattern' is the one part that reads nodes: it finds the nodes a
-- match can use, with any way of reading them.
module Models.PathPattern.Match
  ( Component (..),
    Partial (..),
    Resolution (..),
    Witness (..),
    ConcreteHop (..),
    ConcreteRoute (..),
    Lookup (..),
    lookupIn,
    GraphReader (..),
    readingLookup,
    NodeRead,
    readingOnce,
    isThere,
    edgesFor,
    patternComponents,
    matchPattern,
    matchPatternWithin,
    loadPattern,
    witnesses,
    vertexValue,
    concreteRoutes,
    targets,
    candidateNodes,
    candidateSteps,
    answers,
    selectedRoutes,
    selectedLastHops,
    firstSelectedRoute,
    routeLastEdges,
    firstWitnessKey,
    concreteEdge,
    stepEdges,
    reportUntested,
  )
where

import Control.Monad.State.Strict qualified as S
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Models.Connect
import Models.Edge
import Models.Graph (Graph' (..))
import Models.Label
import Models.NID
import Models.Node
import Models.Path (TypedLabel)
import Models.PathPattern
import MyPrelude

-- | A connected group of variables and the edges touching them. An edge
-- between two bound vertices is a component without variables.
data Component = Component
  { vars :: Set VarId,
    -- | in order of first appearance along the routes
    edges :: [EdgeId]
  }
  deriving stock (Eq, Ord, Show)

-- | One way of satisfying one component.
data Partial = Partial
  { nodes :: Map VarId NID,
    labels :: Map EdgeId KnownLabel
  }
  deriving stock (Eq, Ord, Show)

-- | The matches of one alternative. The witnesses are the cartesian product
-- of the component lists, none of which is empty. No components at all is a
-- match too, that of a path without a step (@ls \@@).
data Resolution = Resolution
  { patternPath :: PatternPath,
    current :: Maybe NID,
    components :: [(Component, [Partial])],
    -- | The components cut down to the edges of the first route, with each way
    -- of walking those that is part of a solution. The solutions multiply with
    -- the ways of walking the other routes, and commands mostly need only the
    -- first.
    firstWalks :: [(Component, [Partial])],
    -- | The nodes of the variables of components without cycles, in which
    -- each candidate and each step between two of them is part of a solution.
    reached :: ~(Map VarId (Set NID)),
    -- | The last steps of the walks of the first route, each once, with the
    -- node that it is taken from, if they can be told without going through
    -- the walks. Going up and down through a node, these multiply.
    lastHops :: ~(Maybe [(NID, ConcreteHop)])
  }
  deriving stock (Eq, Show)

-- | A complete match.
data Witness = Witness
  { nodes :: Map VarId NID,
    labels :: Map EdgeId KnownLabel
  }
  deriving stock (Eq, Ord, Show)

-- | A traversed edge: its direction of traversal, label and the node reached.
data ConcreteHop = ConcreteHop
  { direction :: Direction,
    label :: KnownLabel,
    target :: NID
  }
  deriving stock (Eq, Ord, Show)

data ConcreteRoute = ConcreteRoute {root :: NID, hops :: [ConcreteHop]}
  deriving stock (Eq, Ord, Show)

-- | Access to the graph being matched against
data Lookup = Lookup
  { node :: NID -> Maybe (Node KnownLabel ()),
    -- | the labels that a literal label finds
    named :: TypedLabel -> Set KnownLabel
  }

-- | A graph whose labels are texts
lookupIn :: forall a. Graph' NID Text a -> Lookup
lookupIn g =
  Lookup {node = (`lookup` nodes), named = setFromList . toList . map textLabel . textOfTyped}
  where
    nodes = map (mapLabels textLabel . void) (g.nodeMap :: Map NID (Node Text a))

-- * Components

patternComponents :: PatternPath -> [Component]
patternComponents p =
  sortOn (\c -> headMay c.edges >>= (`lookup` edgeIndex)) $
    map finish (toList grouped)
  where
    specs = patternEdges p
    order = edgeOrder p
    edgeIndex :: Map EdgeId Int
    edgeIndex = mapFromList (zip order [0 :: Int ..])
    -- union-find over variables linked by an edge between two variables.
    -- The smaller group goes under the root of the larger, which keeps
    -- every walk to a root logarithmic; which variable of a group is its
    -- root does not matter below.
    parents :: Map VarId VarId
    parents = fst (foldl' linkVars (mempty, mempty) (toList specs))
    linkVars ::
      (Map VarId VarId, Map VarId Int) ->
      EdgeSpec ->
      (Map VarId VarId, Map VarId Int)
    linkVars (!ps, !sizes) spec = case (spec.source, spec.target) of
      (Var a, Var b)
        | ra /= rb ->
            ( insertMap child root ps,
              insertMap root (sizeOf ra + sizeOf rb) sizes
            )
        where
          ra = findRoot ps a
          rb = findRoot ps b
          sizeOf v = findWithDefault (1 :: Int) v sizes
          (child, root) = if sizeOf ra < sizeOf rb then (ra, rb) else (rb, ra)
      _ -> (ps, sizes)
    findRoot ps v = maybe v (findRoot ps) (lookup v ps)
    keyOf e spec = case (spec.source, spec.target) of
      (Var a, _) -> Left (findRoot parents a)
      (_, Var b) -> Left (findRoot parents b)
      _ -> Right e
    grouped :: Map (Either VarId EdgeId) [EdgeId]
    grouped =
      map reverse $
        Map.fromListWith
          (++)
          [(keyOf e spec, [e]) | e <- order, Just spec <- [lookup e specs]]
    finish es =
      Component
        { vars =
            setFromList
              [ v
              | e <- es,
                Just spec <- [lookup e specs],
                Var v <- [spec.source, spec.target]
              ],
          edges = es
        }

-- * Matching

-- | Match a pattern. 'Nothing' if it has no match.
matchPattern :: Lookup -> Maybe NID -> PatternPath -> Maybe Resolution
matchPattern = matchPatternWithin mempty

-- | Like 'matchPattern', restricting the variables to the candidates that
-- 'loadPattern' left. No other sets may be given: what they are known to fit is
-- not looked at again.
matchPatternWithin ::
  Map VarId (Set NID) ->
  Lookup ->
  Maybe NID ->
  PatternPath ->
  Maybe Resolution
matchPatternWithin candidates graph cur p = do
  values <- boundNodes graph cur p
  let solve c = (c, walks values c.edges (Partial mempty mempty))
      comps = map solve (patternComponents p)
  guard $ all (not . null . snd) comps
  pure
    Resolution
      { patternPath = p,
        current = cur,
        components = comps,
        firstWalks = mapMaybe (walkFirst values . fst) comps,
        reached = Map.restrictKeys candidates (foldMap (.vars) (filter acyclic (map fst comps))),
        lastHops = lastHopsOf values (map fst comps)
      }
  where
    -- 'loadPattern' leaves a node as a candidate only if each step to or from it
    -- can be taken from or to another candidate. Without a cycle nothing else
    -- has to fit, so that each candidate and each such step is part of a
    -- solution. The edges of a component are connected.
    acyclic c =
      all (`member` candidates) c.vars
        && length (filter ((== 2) . length . variables) c.edges)
          == max 0 (length c.vars - 1)
    -- The steps of the first route, each once however many walks lead to it. If
    -- every walk is part of a solution and doesn't come to a variable twice, a
    -- step can be taken however its walk came to it. That the
    -- component has no cycle isn't enough, since the route can also pass a bound
    -- node: in @a/\@/(~a/\@1/a & b)/\@@ the @b@ ties what follows node 1 to
    -- what comes before it.
    lastHopsOf values comps = do
      let first' = NE.head p.routes
          onRoute = [v | h <- first'.hops, v@(Var _) <- [h.target]]
      guard $ all (\c -> null (ofFirst c) || othersBranchOff c) comps
      guard $ length (ordNub onRoute) == length onRoute
      root <- lookup first'.root values
      let accepts v n = case v of
            Var x -> maybe False (member n) (lookup x candidates)
            bound -> lookup bound values == Just n
          -- in the order in which the walks first come to them
          go _ [] = []
          go sources (h : hs)
            | null hs = steps
            | otherwise = go (ordNub (map ((.target) . snd) steps)) hs
            where
              steps =
                [ (s, ConcreteHop h.direction l t)
                | Just spec <- [lookup h.edge specs],
                  s <- sources,
                  (l, t) <- stepEdges graph s spec,
                  accepts h.target t
                ]
      Just (go [root] first'.hops)
    specs = patternEdges p
    firstEdges = setFromList (map (.edge) (NE.head p.routes).hops) :: Set EdgeId
    -- the first route is first in the order of the edges
    ofFirst c = takeWhile (`member` firstEdges) c.edges
    others c = dropWhile (`member` firstEdges) c.edges
    firstVars c = setFromList (concatMap variables (ofFirst c))
    -- Whether every walk of the first route is part of a solution because the
    -- other routes only branch off from it and each other, and never meet again.
    -- 'loadPattern' leaves a node as a candidate only if each step to or from it
    -- can be taken from or to another candidate, so along a branch there is
    -- always a next node. The edges of a component are connected, so there is no
    -- cycle if each of the others that links two variables adds one.
    othersBranchOff c =
      all (`member` candidates) c.vars
        && length (filter ((== 2) . length . variables) (others c))
          == length (c.vars `difference` firstVars c)
    walkFirst values c = do
      let rest = others c
          canBeCompleted walked = not (null (walks values rest walked))
      guard $ not (null (ofFirst c))
      Just
        ( Component {vars = firstVars c, edges = ofFirst c},
          (if othersBranchOff c then id else filter canBeCompleted) $
            walks values (ofFirst c) (Partial mempty mempty)
        )
    variables e = [v | Just spec <- [lookup e specs], Var v <- [spec.source, spec.target]]
    -- every way of walking the edges in order that agrees with what is bound
    walks values = go
      where
        valueOf partial = \case
          Var v -> lookup v partial.nodes
          v -> lookup v values
        go [] partial = [partial]
        go (e : es) partial = case lookup e specs of
          Nothing -> error "matchPattern: unknown edge"
          Just spec -> do
            source <- case valueOf partial spec.source of
              Just s -> [s]
              Nothing -> error "matchPattern: edge source is unbound"
            (label, reached) <- stepEdges graph source spec
            partial' <- case spec.target of
              Var v -> case lookup v partial.nodes of
                Just existing -> [partial | existing == reached]
                Nothing -> do
                  guard (testAccepts (vertexTest p spec.target) reached)
                  guard (maybe True (member reached) (lookup v candidates))
                  [Partial (insertMap v reached partial.nodes) partial.labels]
              bound -> [partial | lookup bound values == Just reached]
            go es (Partial partial'.nodes (insertMap e label partial'.labels))

-- | The nodes of the vertices that aren't variables. 'Nothing' if one isn't
-- there or fails its test.
boundNodes :: Lookup -> Maybe NID -> PatternPath -> Maybe (Map PVertex NID)
boundNodes graph cur p = mapFromList <$> sequence [(v,) <$> node v | v <- patternVertices p, not (isVar v)]
  where
    isVar = \case
      Var _ -> True
      _ -> False
    node v = do
      n <- case v of
        Current -> cur
        Fixed n -> Just n
        Var _ -> Nothing
      n <$ guard (testAccepts (vertexTest p v) n && isJust (graph.node n))

-- | How the graph is read. A node that isn't there is 'Nothing'.
data GraphReader m = GraphReader
  { -- | a node with its edges in a direction, and of those only the ones with
    -- one of the labels if labels are given ('edgesOfNode'): a node with many
    -- edges of which a match takes few is read without the others, and without
    -- what is known of their labels. There may be more edges than asked for,
    -- and all that it gave of the node before are among them.
    readEdges ::
      NID -> Direction -> Maybe (Set LabelRef) -> m (Maybe (Node KnownLabel ())),
    -- | the labels that a literal label finds
    readNamed :: TypedLabel -> m (Set KnownLabel),
    -- | told of labels that a regex can't test, since a text of theirs isn't
    -- on this device, and what the path says to do then ('missingTexts'). If
    -- the regex waits for them, this ends the reading, to begin again once
    -- they are here.
    untested :: Maybe MissingTexts -> Set KnownLabel -> m (),
    -- | which of the nodes that a step of the pattern leads to are looked at,
    -- given whether a step goes on from them, so that they are read. What is
    -- found among them matches in the whole graph.
    lookedAt :: Bool -> Set NID -> m (Set NID)
  }

-- | Read what a lookup has
readingLookup :: (Applicative m) => Lookup -> GraphReader m
readingLookup graph =
  GraphReader
    { readEdges = \n _ _ -> pure (graph.node n),
      readNamed = pure . graph.named,
      untested = \_ _ -> pure (),
      lookedAt = \_ -> pure
    }

-- | What 'readingOnce' has read of a node that is there
data NodeRead = NodeRead
  { node :: Node KnownLabel (),
    -- | which of its edges those are: the ones in a direction, with a label or
    -- all of them
    has :: Set (Direction, Maybe LabelRef)
  }

-- | A reader that keeps what it reads, here given a reader that gives just what
-- is asked for: of a node only the edges are read that it doesn't have yet,
-- and nothing of one that isn't there, which is kept as 'Nothing'. What it keeps
-- holds only as long as nothing changes the graph.
readingOnce ::
  (Monad m) =>
  GraphReader m ->
  GraphReader (S.StateT (Map NID (Maybe NodeRead)) m)
readingOnce reader =
  GraphReader
    { readEdges = \n direction labels -> do
        before <- S.gets (lookup n)
        let known = join before
            isRead l = any (member (direction, l) . (.has)) known
            lacking = filterSet (not . isRead . Just) <$> labels
        if isJust before && (isNothing known || isRead Nothing || lacking == Just mempty)
          then pure ((.node) <$> known)
          else do
            found <- lift (reader.readEdges n direction lacking)
            let asked = maybe (singletonSet Nothing) (Set.map Just) lacking
                now =
                  found <&> \new ->
                    NodeRead
                      (maybe new (withEdgesOf new . (.node)) known)
                      (Set.map (direction,) asked <> foldMap (.has) known)
            S.modify' (insertMap n now)
            pure ((.node) <$> now),
      readNamed = lift . reader.readNamed,
      untested = \setting -> lift . reader.untested setting,
      lookedAt = \goesOn -> lift . reader.lookedAt goesOn
    }
  where
    withEdgesOf new old =
      old
        { incoming = old.incoming <> new.incoming,
          outgoing = old.outgoing <> new.outgoing
        }

-- | Whether the node is there
isThere :: (Functor m) => GraphReader m -> NID -> m Bool
isThere reader n = isJust <$> reader.readEdges n Out (Just mempty)

-- | Which edges a step can take from a node, for 'readEdges', given the labels
-- that a literal label finds
edgesFor :: (TypedLabel -> Set KnownLabel) -> EdgeSpec -> (Direction, Maybe (Set LabelRef))
edgesFor named spec =
  ( spec.direction,
    case spec.matcher of
      MLiteral l -> Just (Set.map withoutInfo (named l))
      _ -> Nothing
  )

-- | Tell the reader of the labels of a node's edges that the step can't test.
-- One that a text which is here decides is not among them.
reportUntested ::
  (Applicative m) => GraphReader m -> EdgeSpec -> Node KnownLabel a -> m ()
reportUntested reader spec n = case spec.matcher of
  MRegex r ->
    let lacking =
          setFromList
            [ l
            | c <- toList case spec.direction of
                Out -> n.outgoing
                In -> n.incoming,
              let l = c.transition,
              not (null (unreadTexts l)),
              not (any (matcherAccepts spec.matcher) (labelTexts l))
            ]
     in unless (null lacking) (reader.untested (missingTexts r) lacking)
  _ -> pure ()

-- | Propagate candidate sets along the pattern edges until a fixpoint,
-- reading every node that is a candidate source of an edge, as much of it
-- as the edges from it need ('GraphReader'). 'Nothing' if some vertex has
-- no candidate left.
loadPattern ::
  (Monad m) =>
  GraphReader m ->
  NID ->
  PatternPath ->
  m (Maybe (Map VarId (Set NID), Lookup))
loadPattern reader cur p = do
  named <- sequenceA (Map.fromSet reader.readNamed literals)
  let lookupLoaded loaded =
        Lookup
          { node = (`lookup` loaded),
            named = \t -> findWithDefault mempty t named
          }
      initial :: Map PVertex (Set NID)
      initial =
        mapFromList
          [(v, singletonSet n) | v <- patternVertices p, Just n <- [bound v]]
  -- whether they are there; their edges are read as a step needs them
  loaded0 <-
    foldlM (load (Out, Just mempty)) mempty (concatMap toList initial)
  let loop cands loaded = do
        (cands', loaded') <- forward lookupLoaded cands loaded
        let cands'' = backward (lookupLoaded loaded') cands'
        if
          | any null cands'' -> pure Nothing
          | cands'' == cands -> pure (Just (cands'', loaded'))
          | otherwise -> loop cands'' loaded'
  loop initial loaded0 <&> fmap \(cands, loaded) ->
    (mapFromList [(v, s) | (Var v, s) <- mapToList cands], lookupLoaded loaded)
  where
    bound = \case
      Current -> Just cur
      Fixed n -> Just n
      Var _ -> Nothing
    specs = patternEdges p
    ordered = [s | e <- edgeOrder p, Just s <- [lookup e specs]]
    literals = setFromList [t | s <- ordered, MLiteral t <- [s.matcher]] :: Set TypedLabel
    -- the node with its edges in a direction (with one of the labels)
    load (direction, labels) loaded n =
      maybe loaded (\node -> Map.insert n node loaded)
        <$> reader.readEdges n direction labels
    forward lookupLoaded cands0 loaded0 =
      foldlM
        ( \(cands, loaded) spec -> do
            let sources = findWithDefault mempty spec.source cands
            loaded' <-
              foldlM
                (load (edgesFor (lookupLoaded loaded).named spec))
                loaded
                (toList sources)
            for_ (toList sources) \s ->
              for_ (lookup s loaded') (reportUntested reader spec)
            let reached =
                  setFromList
                    [ t
                    | s <- toList sources,
                      (_, t) <- stepEdges (lookupLoaded loaded') s spec,
                      testAccepts (vertexTest p spec.target) t
                    ]
                narrowed = case lookup spec.target cands of
                  Nothing -> reached
                  Just existing -> intersection existing reached
            looked <- reader.lookedAt (spec.target `elem` map (.source) ordered) narrowed
            pure (insertMap spec.target looked cands, loaded')
        )
        (cands0, loaded0)
        ordered
    backward graph cands0 =
      foldl'
        ( \cands spec ->
            let targetsOk = findWithDefault mempty spec.target cands
                keep s =
                  any
                    ((`member` targetsOk) . snd)
                    (stepEdges graph s spec)
             in adjustMap (filterSet keep) spec.source cands
        )
        cands0
        (reverse ordered)

-- | The edges a pattern edge can take from a node, in label/node order.
--
-- A literal label is looked up rather than tried against every edge of the
-- node: the edges of a node are ordered by label first.
stepEdges :: Lookup -> NID -> EdgeSpec -> [(KnownLabel, NID)]
stepEdges graph source spec = case graph.node source of
  Nothing -> []
  Just n -> map pairOfConnect (accepted (connects n))
  where
    connects n = case spec.direction of
      Out -> n.outgoing
      In -> n.incoming
    accepted :: Set (Connect KnownLabel) -> [Connect KnownLabel]
    accepted connected = case spec.matcher of
      MLiteral t -> concatMap (labelled connected) (toList (graph.named t))
      MWild -> Set.toAscList connected
      regex ->
        filter
          (any (matcherAccepts regex) . labelTexts . (.transition))
          (Set.toAscList connected)
    labelled connected l =
      Set.toAscList
        . Set.takeWhileAntitone (\c -> c.transition == l)
        $ Set.dropWhileAntitone (\c -> c.transition < l) connected

-- * One part of the matches

-- | The nodes that a vertex can be, given those for the variables and the
-- current node
candidateNodes :: Map VarId (Set NID) -> NID -> PVertex -> Set NID
candidateNodes candidates cur = \case
  Current -> singletonSet cur
  Fixed n -> singletonSet n
  Var v -> findWithDefault mempty v candidates

-- | The edges that a pattern edge can take from these nodes, each with the
-- node that it is taken from
candidateSteps ::
  Map VarId (Set NID) -> Lookup -> NID -> EdgeSpec -> [(NID, (KnownLabel, NID))]
candidateSteps candidates graph cur spec =
  [ (s, step)
  | s <- toList (candidateNodes candidates cur spec.source),
    step <- stepEdges graph s spec
  ]

-- | The nodes of some variables, and with 'Nothing' the answer, of matches. The
-- columns are those that each row has.
data Table a = Table
  { columns :: Set (Maybe VarId),
    rows :: Set (Map (Maybe VarId) (Either NID a))
  }

-- | What matches have at some edges, which all have to agree on it: the answer
-- that each of these edges gives from the label and the node that it goes to.
-- 'Nothing' is the answer of matches in which none of them does.
--
-- There can be very many matches, so this doesn't go through them: the edges
-- are tables, and one variable after the other is forgotten once the tables
-- that have it are joined. The first argument takes what is gone through of a
-- table. If that isn't all of it, answers can be missing.
answers ::
  forall a m.
  (Ord a, Monad m) =>
  (forall x. [x] -> m [x]) ->
  Set EdgeId ->
  ((KnownLabel, NID) -> a) ->
  Map VarId (Set NID) ->
  Lookup ->
  NID ->
  PatternPath ->
  m (Set (Maybe a))
answers takeOf answering answer candidates graph cur p =
  case boundNodes graph (Just cur) p of
    Nothing -> pure mempty
    Just _ ->
      Set.map ((either (const Nothing) Just =<<) . lookup Nothing) . (.rows)
        <$> (forget =<< traverse table (mapToList (patternEdges p)))
  where
    variables spec = setFromList [v | Var v <- [spec.source, spec.target]] :: Set VarId
    -- the others need no column
    shared =
      Map.keysSet . Map.filter (> 1) $
        Map.fromListWith (+) [(v, 1 :: Int) | s <- toList (patternEdges p), v <- toList (variables s)]
    table :: (EdgeId, EdgeSpec) -> m (Table a)
    table (e, spec) = do
      steps <- takeOf (candidateSteps candidates graph cur spec)
      pure
        Table
          { columns =
              Set.map Just (variables spec `intersection` shared)
                <> setFromList [Nothing | e `member` answering],
            rows =
              setFromList
                [ mapFromList $
                    [(Just v, Left n) | (Var v, n) <- [(spec.source, s), (spec.target, t)], v `member` shared]
                      <> [(Nothing, Right (answer step)) | e `member` answering]
                | (s, step@(_, t)) <- steps,
                  t `member` candidateNodes candidates cur spec.target,
                  spec.source /= spec.target || s == t
                ]
          }
    -- the variable of which the joined table has the fewest columns is next
    forget tables = case sortOn (length . snd) (mapToList beside) of
      [] -> joined tables
      (v, _) : _ -> do
        let (with, without) = partition (member v . (.columns)) tables
        t <- joined with
        forget (Table {columns = deleteSet v t.columns, rows = Set.map (deleteMap v) t.rows} : without)
      where
        beside = Map.fromListWith (<>) [(v, t.columns) | t <- tables, v@(Just _) <- toList t.columns]
    joined tables = case sortOn (length . (.rows)) tables of
      [] -> pure (Table mempty (singletonSet mempty))
      t : ts -> foldM join' t ts
    join' :: Table a -> Table a -> m (Table a)
    join' xs ys =
      Table (xs.columns <> ys.columns) . setFromList
        <$> takeOf [x <> y | y <- toList ys.rows, x <- findWithDefault [] (common y) byCommon]
      where
        common row = Map.restrictKeys row (xs.columns `intersection` ys.columns)
        byCommon = Map.fromListWith (<>) [(common x, [x]) | x <- toList xs.rows]

-- * Witnesses and projections

-- | All complete matches, component-major. The first is the
-- lexicographically smallest by concrete routes.
witnesses :: Resolution -> [Witness]
witnesses r = combine (map snd r.components)

combine :: [[Partial]] -> [Witness]
combine = foldr step [Witness mempty mempty]
  where
    step partials rest =
      [ Witness (p.nodes <> w.nodes) (p.labels <> w.labels)
      | p <- partials,
        w <- rest
      ]

vertexValue :: Resolution -> Witness -> PVertex -> NID
vertexValue r w = \case
  Current -> fromMaybe (error "vertexValue: no current node") r.current
  Fixed n -> n
  Var v -> fromMaybe (error "vertexValue: unbound variable") (lookup v w.nodes)

concreteRoute :: Resolution -> Witness -> Route -> ConcreteRoute
concreteRoute r w rt =
  ConcreteRoute
    (vertexValue r w rt.root)
    [ ConcreteHop h.direction (label h.edge) (vertexValue r w h.target)
    | h <- rt.hops
    ]
  where
    label e = fromMaybe (error "concreteRoute: unlabelled edge") (lookup e w.labels)

concreteRoutes :: Resolution -> Witness -> [ConcreteRoute]
concreteRoutes r w = map (concreteRoute r w) (toList r.patternPath.routes)

-- | The solutions of the component that each edge or variable of the pattern
-- belongs to, or for one of the first route only the walks of that route. Each
-- belongs to exactly one component. Built once for a resolution, so that its
-- routes need not each look through every component.
solutionsBy :: (Ord k) => (Component -> [k]) -> Resolution -> Map k [Partial]
solutionsBy keysOf r = byKey r.firstWalks <> byKey r.components
  where
    byKey cs = mapFromList [(k, ps) | (c, ps) <- cs, k <- keysOf c]

-- | Every node an output can be.
targets :: Resolution -> Set NID
targets r = foldMap endValues ends
  where
    -- many routes may end at one vertex
    ends :: Set PVertex
    ends = setFromList (map routeEnd (toList r.patternPath.routes))
    byVar = solutionsBy (toList . (.vars)) r
    endValues = \case
      Var v | Just ns <- lookup v r.reached -> ns
      Var v ->
        setFromList
          [ n
          | p <- findWithDefault [] v byVar,
            Just n <- [lookup v p.nodes]
          ]
      bound -> singletonSet (vertexValue r (Witness mempty mempty) bound)

-- | Every concrete version of route 0, in witness order. Each is there once:
-- 'stepEdges' lists an edge once, so two walks differ in the label or the node
-- of a step.
selectedRoutes :: Resolution -> [ConcreteRoute]
selectedRoutes r =
  [concreteRoute r w selected | w <- combine (map snd r.firstWalks)]
  where
    selected :| _ = r.patternPath.routes

-- | The last step of every concrete version of route 0, with the node that it
-- is taken from, in the order of 'selectedRoutes'. 'Nothing' if the route has
-- no step.
selectedLastHops :: Resolution -> Maybe [(NID, ConcreteHop)]
selectedLastHops r
  | null (NE.head r.patternPath.routes).hops = Nothing
  | otherwise = Just (fromMaybe (ordNub (mapMaybe lastHop (selectedRoutes r))) r.lastHops)
  where
    lastHop rt = case reverse rt.hops of
      h : before : _ -> Just (before.target, h)
      [h] -> Just (rt.root, h)
      [] -> Nothing

firstSelectedRoute :: Resolution -> ConcreteRoute
firstSelectedRoute r = case selectedRoutes r of
  selected : _ -> selected
  [] -> error "firstSelectedRoute: a resolution always has a witness"

-- | The possible last edges of each route with at least one hop, in stored
-- orientation.
routeLastEdges :: Resolution -> Map Int (Set (Edge KnownLabel))
routeLastEdges r =
  mapFromList
    [ (i, setFromList (map lastEdge (solutions h.edge)))
    | (i, rt) <- zip [0 ..] (toList r.patternPath.routes),
      Just h <- [lastMay rt.hops],
      -- both ends of the edge are bound or in its component
      let origin = case reverse rt.hops of
            _ : before : _ -> before.target
            _ -> rt.root
          lastEdge p =
            let w = Witness p.nodes p.labels
             in concreteEdge
                  (vertexValue r w origin)
                  ConcreteHop
                    { direction = h.direction,
                      label = labelIn p h.edge,
                      target = vertexValue r w h.target
                    }
    ]
  where
    byEdge = solutionsBy (.edges) r
    solutions e =
      fromMaybe (error "routeLastEdges: edge outside every component") $
        lookup e byEdge
    labelIn p e =
      fromMaybe (error "routeLastEdges: unlabelled edge") (lookup e p.labels)

-- | The stored edge for a hop taken from a node.
concreteEdge :: NID -> ConcreteHop -> Edge KnownLabel
concreteEdge origin h = case h.direction of
  Out -> Edge origin h.label h.target
  In -> Edge h.target h.label origin

-- | Orders alternatives by their smallest witness.
firstWitnessKey :: Resolution -> [ConcreteRoute]
firstWitnessKey r = case witnesses r of
  w : _ -> concreteRoutes r w
  [] -> []

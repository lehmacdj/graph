-- | Command policy on top of route patterns (docs/path-route-ir.md,
-- Selection). Queries append @/\@@ before compiling, so that every output meets
-- at one node; construction does not. The engine itself adds no defaults.
module Graph.PathPattern.Execution
  ( PathReading,
    queryPath,
    resolveCommandQuery,
    queryTargets,
    Constructed (..),
    AsTyped (..),
    plainlyTyped,
    renderRefusal,
    constructPath,
    constructTag,
    UnderParents (..),
    relabelPath,
    moveSelectedEdges,
    copySelectedEdges,
    removeSelectedEdges,
    edgesToRemove,
    completionReads,
    completionTransitions,
    renderChoiceError,
    labelFromTyped,
    atLocation,
  )
where

import Control.Monad.State.Strict qualified as S
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Error.UserError
import Error.Warn (Warn, warnText)
import Graph.FreshNID
import Graph.GraphMetadataEditing
import Graph.Labels
import Graph.PathPattern.ForOne (ForOne, resolvingOne)
import Graph.PathPattern.Resolve (ResolvedPath (..), graphReader, resolveQuery)
import Graph.SystemNodes.Shared (labelsNID)
import Models.Command (MaxRepairs)
import Models.Connect
import Models.Edge
import Models.Label
import Models.NID
import Models.Node
import Models.Path.Here
import Models.Path.Simple qualified as P
import Models.PathPattern hiding (route)
import Models.PathPattern.Admit (Shrinking (..), checkExpansion, expansionLimit, refusalCode, refusals, shrinking)
import Models.PathPattern.Compile (checkCopies, compilePath)
import Models.PathPattern.Match
import Models.PathPattern.Residuate
import Models.PathPattern.Suggest
  ( Written (..),
    alternativeChoices,
    joinAfter,
    reassociate,
    renderSurfacePath,
    stepAsTyped,
    suggestPaths,
    typedTimes,
    writtenSteps,
  )
import MyPrelude

type PathReading r = LabelledReading r

-- | Query convergence is command policy, not part of compilation.
queryPath :: P.Path -> PathQuery
queryPath p = compilePath (p P.:/ P.One)

resolveCommandQuery :: (PathReading r) => NID -> P.Path -> Eff r [Resolution]
resolveCommandQuery cur =
  fmap (.resolutions) . resolveQuery cur . queryPath

queryTargets :: (PathReading r) => NID -> P.Path -> Eff r (Set NID)
queryTargets cur p = foldMap targets <$> resolveCommandQuery cur p

endOf :: ConcreteRoute -> NID
endOf r = maybe r.root (.target) (lastMay r.hops)

-- * Construction

type Constructing r =
  ( PathReading r,
    GraphMetadataEditing :> r,
    FreshNID :> r,
    Warn UserError :> r,
    Error UserError :> r
  )

-- | A command that builds a path made from the path that was typed.
data Construction = Construction
  { -- | for what is said
    name :: Text,
    -- | the path that is built from the path that was typed
    build :: P.Path -> P.Path,
    -- | the path that was typed, from a path that is built (or from one
    -- that chooses some of its possibilities, or one that a refusal
    -- suggests), if it is there
    typed :: P.Path -> Maybe P.Path,
    -- | the path that was typed as the command's arguments
    arguments :: P.Path -> Text
  }

-- | Work out what the path that the command builds from the path typed
-- (the last argument) creates, changing nothing. A path of a refused
-- shape is refused first, whatever the graph holds; the size of a path is
-- estimated from the path typed. If steps have several
-- edges to follow, the error lists the possibilities, each with the command
-- that creates just it, where one can be written: at the prompt's location
-- (the third argument), with @at@ when the path is built from another node.
-- Also returns a note for each side of a union that was left out because
-- it needs a written node that does not exist. The path, and each line
-- listed, is walked within the limit of the command's option
-- @--max-repairs@ (the second argument): a listed command is the
-- command with only its path replaced, so it keeps the option, and is
-- walked as it would be when it is typed.
planConstruction ::
  (PathReading r, Error UserError :> r) =>
  Construction ->
  MaxRepairs ->
  NID ->
  NID ->
  AsTyped ->
  P.Path ->
  Eff r (Maybe Residual, [Text])
planConstruction construction maxRepairs prompt cur asTyped typedPath = do
  -- before the path is compiled, and before the graph is looked at
  for_ (checkExpansion typedPath) $
    throwError . OtherError . renderRefusal name Just asTyped cur typedPath
  -- Nothing is written while the path and the listed lines are walked, so
  -- they share what 'graphReader' has read.
  (leftOut, result, lines') <- flip S.evalStateT mempty do
    (leftOut, result) <-
      residuateNoting limit graphReader noLabels cur (compilePath p)
    lines' <- case chooseRepair <$> result of
      Right (Ambiguous rs) ->
        suggestPaths limit graphReader noLabels cur p $
          take shownPossibilities (toList rs)
      _ -> pure []
    pure (leftOut, result, lines')
  let notes = leftOutNotes construction cur p leftOut
  residuation <- case result of
    Right residuation -> pure residuation
    -- this error names the nodes itself
    Left e@(MissingNodes _) -> failing [] (renderResidualError construction asTyped cur p e)
    Left e -> failing notes (renderResidualError construction asTyped cur p e)
  case chooseRepair residuation of
    NoChange -> pure (Nothing, notes)
    Impossible -> failing notes unsatisfiable
    Ambiguous rs ->
      failing notes (renderChoiceError (map (>>= command) lines') rs)
    Apply r -> pure (Just r, notes)
  where
    name = construction.name
    p = construction.build typedPath
    command line =
      construction.typed line <&> \q ->
        atLocation prompt cur $
          name <> " " <> renderMaxRepairs maxRepairs <> construction.arguments q
    limit = fromMaybe (P.AtMostRepairs defaultMaxRepairs) maxRepairs
    unsatisfiable =
      "This path cannot be constructed: each of its alternatives has a test "
        <> "that a node already there fails (such as an @N naming another node, "
        <> "or %never, which no node passes), and creating nodes and edges "
        <> "cannot change that. Nothing was changed. (Unsatisfiable)"

-- | The option @--max-repairs@ as it is typed, followed by a space, if it
-- was given.
renderMaxRepairs :: MaxRepairs -> Text
renderMaxRepairs = \case
  Nothing -> ""
  Just (P.AtMostRepairs n) -> "--max-repairs " <> tshow n <> " "
  Just P.UnlimitedRepairs -> "--max-repairs unlimited "

-- | Fail with a message, and the notes after it.
failing :: (Error UserError :> r) => [Text] -> Text -> Eff r a
failing notes message =
  throwError (OtherError (intercalate "\n" (stripSuffix' message : notes)))
  where
    -- a message that ends its last line already
    stripSuffix' t = if null notes then t else fromMaybe t (stripSuffix "\n" t)

-- | A note for each alternative that was not built because it needs a
-- written node that does not exist, or the current node (the second
-- argument) when it no longer does: the path as typed with the sides of
-- its unions that give the alternative, and the nodes.
leftOutNotes :: Construction -> NID -> P.Path -> [LeftOut] -> [Text]
leftOutNotes construction cur p leftOut =
  [ "Note: "
      <> construction.name
      <> " left out "
      <> maybe "one side of a union" (\side -> "`" <> renderSurfacePath side <> "`") (lookup l.alternative sides >>= construction.typed)
      <> ", which needs "
      <> case (cur `elem` l.missing, filter (/= cur) (toList l.missing)) of
        (True, []) -> currentNode <> ": it no longer exists; cd to another node."
        (True, written) ->
          currentNode
            <> ", which no longer exists (cd to another node), and "
            <> writtenNodes written
        (False, written) -> writtenNodes written
  | l <- leftOut
  ]
  where
    sides = alternativeChoices p (setFromList (map (.alternative) leftOut))
    currentNode = "the current node " <> tshow cur
    writtenNodes written =
      intercalate ", " (map tshow written)
        <> (if length written > 1 then ": these nodes do not exist" else ": that node does not exist")
        <> ", and a node with a written id is never created."

-- | What a construction says when it fails: the arguments are the
-- command, what the path had as typed, the node it builds from and
-- the path that it builds.
renderResidualError :: Construction -> AsTyped -> NID -> P.Path -> ResidualError -> Text
renderResidualError construction asTyped cur p = \case
  Refused refusal -> renderRefusal construction.name construction.typed asTyped cur p refusal
  MissingNodes ns ->
    -- the current node is not written, and is not created either: it was
    -- deleted after it became the current node
    "This path needs "
      <> case (cur `elem` ns, filter (/= cur) (toList ns)) of
        (True, []) ->
          currentNode
            <> ", which no longer exists: cd to another node to "
            <> construction.name
            <> " from there."
        (True, written) ->
          currentNode
            <> ", which no longer exists (cd to another node), and "
            <> writtenNodes written
        (False, written) -> writtenNodes written
      <> " Nothing was changed. (MissingNodes)"
    where
      currentNode = "the current node " <> tshow cur
      writtenNodes written =
        intercalate ", " (map tshow written)
          <> (if length written > 1 then ", which do not exist" else ", which does not exist")
          <> ", and a node with a written id is never created: "
          <> construction.name
          <> " gives every new node a new id."
  TooManyRepairs n ->
    "Working out what this path creates takes too long: its steps have "
      <> "several edges to follow, and every combination of the edges "
      <> "followed has to be worked out, over all alternatives of the path; "
      <> "there are more combinations than the limit of "
      <> tshow n
      <> ". This does not mean that the path cannot be created. Nothing was "
      <> "changed. Write @N after a step for the node it should go to, or "
      <> "!{@N} for nodes it should not, so that fewer edges can be "
      <> "followed, or raise the limit by giving "
      <> construction.name
      <> " the option --max-repairs N before the path, with N a larger "
      <> "number or unlimited. (TooManyRepairs)"
  AmbiguousLabel t labels _ _ rs ->
    renderAmbiguousLabel t labels
      <> "\n"
      <> renderNumbered (renderResidualWith renderPatchLabel) rs
  UnsupportedLabel m _ _ (r :| []) ->
    "Cannot create the "
      <> renderMatcher m
      <> " edge without a label: give it a literal label. Nothing was "
      <> "changed. (UnsupportedLabel)\n  "
      <> renderResidualWith renderPatchLabel r
      <> "\n"
  UnsupportedLabel m _ _ rs ->
    "Cannot create the "
      <> renderMatcher m
      <> " edge without a label ("
      <> (if length needing > 1 then "possibilities " else "possibility ")
      <> intercalate ", " (map tshow needing)
      <> " below), and even with one this path can be created in "
      <> tshow (length rs)
      <> " ways. "
      <> construction.name
      <> " does not choose one that needs no label; nothing was "
      <> "changed. Give the edge a literal label, or write @N after a step "
      <> "for the node it should go to, or !{@N} for nodes it should not, or "
      <> "keep one side of a +. (UnsupportedLabel)\n"
      <> renderNumbered (renderResidualWith renderPatchLabel) rs
    where
      needing =
        [ i
        | (i, r) <- zip [1 :: Int ..] (toList rs),
          any (isMissing . (.transition)) r.patch.edges
        ]
      isMissing = \case
        Known _ -> False
        _ -> True

-- | Why no edge is created with a text as its label that finds several labels
-- which are not plain
renderAmbiguousLabel :: Text -> NonEmpty KnownLabel -> Text
renderAmbiguousLabel t labels =
  "The label "
    <> tshow t
    <> " finds several labels, and an edge can't be created without choosing "
    <> "one: "
    <> intercalate ", " (map (\l -> tshow t <> tshow l.nid) (toList labels))
    <> ". Nothing was changed. (AmbiguousLabel)"

-- | What the path as typed had that it no longer shows once its directives
-- are expanded.
data AsTyped = AsTyped
  { -- | an @%override(…)@, whose setting for @+@ leaves nothing in it
    override :: Bool,
    -- | where the path as expanded has what each @%targets(…)@ became:
    -- a union of the nodes it finds (@%never ++ \@N ++ …@), which was not
    -- typed
    targets :: [P.Place],
    -- | a @+@ that an @%override({plus = relational}, …)@ around it makes
    -- a @|@
    relationalPlus :: Bool
  }

-- | A path with no directive.
plainlyTyped :: AsTyped
plainlyTyped = AsTyped False [] False

-- | Whether the union at a place of the path as expanded is one that the
-- path as typed has: not one of what a @%targets(…)@ became, which is
-- told by where it is, not by what it looks like (a union of nodes can be
-- typed too).
typedUnion :: AsTyped -> P.Place -> Bool
typedUnion asTyped place = not (any (`isPrefixOf` place) asTyped.targets)

-- | Why a path of a refused shape is not built, with what clashes quoted
-- as it was written, how to write what was probably meant, and the raw
-- code. The arguments are the command's name; the path that was typed, from
-- a path that the command builds ('typed' of 'Construction'), for a
-- rewrite to suggest; what the path had as typed; the node it builds from;
-- and the path that it builds. Nothing was looked at but the path, so the
-- refusal says nothing about the graph.
--
-- A step that the product rule copies is written once, though its
-- alternative has a step for each copy: a message names it once (and
-- says which of the steps typed the same it is, if there are several),
-- says that it is copied ('writtenSteps'), and does not advise leaving
-- out one of its copies. Each rewrite a message suggests is one that does
-- what it says: a join after a copied step only with the user's own path,
-- when that path is built and the join holds together only copies that
-- came the same way; moving the unions that were typed out, or keeping
-- one side of each, only where the estimate is then within the limit (for
-- every way to keep one).
renderRefusal ::
  Text -> (P.Path -> Maybe P.Path) -> AsTyped -> NID -> P.Path -> Refusal -> Text
renderRefusal name typed asTyped cur surface refusal =
  body <> " Nothing was changed. (" <> refusalCode refusal <> ")"
  where
    shown q = "`" <> renderSurfacePath q <> "`"
    listed = \case
      [] -> ""
      [x] -> x
      xs -> intercalate ", " (initEx xs) <> " and " <> lastEx xs
    -- choices to make: "x, y, or z"
    either' = \case
      [x] -> x
      [x, y] -> x <> " or " <> y
      xs -> intercalate ", " (initEx xs) <> ", or " <> lastEx xs
    capitalised :: Text -> Text
    capitalised t = toUpper (take 1 t) <> drop 1 t
    request (Request steps) = case steps of
      [step] -> shown step.route
      _ -> "the node where " <> listed (map (shown . (.route)) steps) <> " meet"

    -- the written step that a step of an alternative is a copy of
    indexIn :: Maybe Written -> Step -> Maybe Int
    indexIn written s = written >>= \w -> lookup s.edge w.copyOf
    -- a written step, quoted as typed
    writtenStep :: Maybe Written -> Int -> Text
    writtenStep written i = "`" <> maybe "" (`stepAsTyped` i) written <> "`"
    -- how many steps of the alternative are copies of a written step
    copiesOf :: Maybe Written -> Int -> Int
    copiesOf written i =
      maybe 0 (\w -> length (filter (== i) (toList w.copyOf))) written
    -- that a written step is copied: "The step `S` is written once, but
    -- the product rule copies it into 3 walks", with what comes between
    -- the step and the verb
    copiedStep :: Text -> Maybe Written -> Int -> Text
    copiedStep between written i =
      "The step "
        <> writtenStep written i
        <> between
        <> case maybe (1, 1) (`typedTimes` i) written of
          (1, _) -> " is written once, but the product rule copies it into "
          (n, k) ->
            " is written "
              <> times n
              <> " in this path; the product rule copies the "
              <> ordinal k
              <> " of them into "
        <> tshow (copiesOf written i)
        <> " walks"
    -- the same, inside a list: "`S` (written once, and the product rule
    -- copies it into 3 walks"
    copiedInList :: Maybe Written -> Int -> Text
    copiedInList written i =
      writtenStep written i
        <> " ("
        <> case maybe (1, 1) (`typedTimes` i) written of
          (1, _) -> "written once"
          (n, k) -> "the " <> ordinal k <> " of the " <> tshow n <> " written"
        <> ", and the product rule copies it into "
        <> tshow (copiesOf written i)
        <> " walks"
    times = \case
      2 -> "twice"
      n -> tshow n <> " times"
    ordinal :: Int -> Text
    ordinal k = case k of
      1 -> "first"
      2 -> "second"
      3 -> "third"
      4 -> "fourth"
      5 -> "fifth"
      6 -> "sixth"
      7 -> "seventh"
      8 -> "eighth"
      9 -> "ninth"
      10 -> "tenth"
      _
        | (k `mod` 100) `elem` [11, 12, 13] -> tshow k <> "th"
        | k `mod` 10 == 1 -> tshow k <> "st"
        | k `mod` 10 == 2 -> tshow k <> "nd"
        | k `mod` 10 == 3 -> tshow k <> "rd"
        | otherwise -> tshow k <> "th"
    -- quotes of copies, each different one once, with how many copies it
    -- quotes: `b` twice and `b/!{@0}`
    copyQuotes :: [Text] -> Text
    copyQuotes quotes =
      listed
        [ q <> case length (filter (== q) quotes) of
            1 -> ""
            n -> " " <> times n
        | q <- ordNub quotes
        ]
    -- the copies of a step that something names, among all its copies:
    -- "its copies `x` and `y`", "its copies, `b` twice and `c`," or "2 of
    -- its copies, `x` and `y`,"
    theCopies :: Int -> [Text] -> Text
    theCopies total quotes
      | length quotes == total && length (ordNub quotes) == total =
          "its copies " <> listed quotes
      | length quotes == total = "its copies, " <> copyQuotes quotes <> ","
      | otherwise =
          tshow (length quotes) <> " of its copies, " <> copyQuotes quotes <> ","
    -- the steps grouped by the written step they are copies of, in the
    -- order they come; a step that cannot be lined up with the path as
    -- written is a group of its own
    grouped :: Maybe Written -> [Step] -> [(Maybe Int, [Step])]
    grouped written steps =
      [ (either (const Nothing) Just k, filter ((== k) . key) steps)
      | k <- ordNub (map key steps)
      ]
      where
        key s = maybe (Left s.edge) Right (indexIn written s)
    -- the path with a join after a written step: only when the path of the
    -- alternative is the whole path as written (no other side of a union
    -- would be left out, and no %override(…) was typed around it), when
    -- every copy of the step came the same way (from the same node, the
    -- last one before it that is one node in every walk, through copies
    -- of the same written steps: a join would otherwise make walks meet
    -- that were kept apart, as the copies of b in (p & q)/b/(c & d), but
    -- not in (p & q)/@/b/(c & d)), and when the path with the join is one that a
    -- command runs (it copies no meeting point) and that the command builds;
    -- the path given is the one typed for that
    joined :: PatternPath -> Maybe Written -> Int -> Maybe P.Path
    joined alternative written i = do
      w <- written
      guard (not asTyped.override)
      guard (renderSurfacePath (reassociate w.path) == renderSurfacePath (reassociate surface))
      let -- the steps into each vertex
          into = Map.fromListWith (+) [(e.target, 1 :: Int) | e <- toList (patternEdges alternative)]
          -- a vertex that is one node in every walk: a written node, the
          -- node built from, or one where steps meet (a join)
          oneNode = \case
            v@(Var _) -> findWithDefault 0 v into > 1
            _ -> True
          -- the way a copy came: from the last such node before it,
          -- through copies of which written steps
          wayOf root before =
            let starts = zip (root : map (.target) before) (inits before <&> length)
                (start, k) = fromMaybe (root, 0) (lastMay (filter (oneNode . fst) starts))
             in (start, map (\b -> lookup b.edge w.copyOf) (drop k before))
          ways =
            ordNub
              [ wayOf r.root before
              | r <- toList alternative.routes,
                (before, h) <- zip (inits r.hops) r.hops,
                lookup h.edge w.copyOf == Just i
              ]
      guard (length ways == 1)
      let q = joinAfter i w.path
      guard (isRight (checkCopies q))
      typedQ <- typed q
      guard (isNothing (checkExpansion typedQ) && null (refusals cur (compilePath q)))
      pure typedQ
    joinAdvice q =
      "If the walks are to go on from one edge of it, write a join after it: "
        <> renderSurfacePath q
        <> ". Otherwise "

    body = case refusal of
      ExpansionTooLarge _ ->
        let shrink = shrinking (typedUnion asTyped) surface
         in "This path is too large for "
              <> name
              <> ": its size, estimated from the path as written, is more "
              <> "than the limit of "
              <> tshow expansionLimit
              <> " route steps over all its alternatives. "
              <> ( if shrink.movedOut
                     then
                       if asTyped.relationalPlus
                         then
                           -- a + made | is not moved out: its copies can
                           -- take different sides, and moved out they
                           -- could not
                           "The estimate counts a union that the product rule "
                             <> "copies as if each copy took a side of its own. "
                             <> "The copies of a ++ union all take the same "
                             <> "side, and so do those of a + that "
                             <> name
                             <> " reads as ++, but not those of a + that an "
                             <> "%override({plus = relational}, …) makes |. "
                             <> "Written with its ++ unions and the + that "
                             <> name
                             <> " reads as ++ outside the rest of the path, as "
                             <> "in a/(c & d) ++ b/(c & d) for (a ++ b)/(c & d), "
                             <> "the path means the same and its estimate is "
                             <> "within the limit. "
                         else
                           "The estimate counts a + or ++ union that the "
                             <> "product rule copies as if each copy took a "
                             <> "side of its own, though the copies all take "
                             <> "the same side. Written with its + and ++ "
                             <> "unions outside the rest of the path, as in "
                             <> "a/(c & d) ++ b/(c & d) for (a ++ b)/(c & d), "
                             <> "the path means the same and its estimate is "
                             <> "within the limit. "
                     else ""
                 )
              <> capitalised
                ( either'
                    ( ["write it so" | shrink.movedOut]
                        <> ["keep one side of each union" | shrink.oneSide]
                        <> ["create the path with several commands"]
                    )
                )
              <> "."
      ReturnsToMeetingPoint before again ->
        "This path leaves an unnamed node and comes back to it: "
          <> shown again
          <> " returns to the node that "
          <> shown before
          <> " reaches, and "
          <> name
          <> " does not build a route that visits an unnamed node twice. "
          <> "Write a node that exists there both times, as in a/@N/a/@N, "
          <> "or create the node first and use its id in a second command."
      WildcardJoin alternative wild others ->
        let written = writtenSteps surface alternative
            copies = case indexIn written wild of
              Just i -> [o | o <- others, indexIn written o == Just i]
              Nothing -> []
            rest = [o | o <- others, o `notElem` copies]
         in case indexIn written wild of
              Just i
                | not (null copies) ->
                    copiedStep " has no label and" written i
                      <> ", and "
                      <> theCopies
                        (copiesOf written i)
                        (map (shown . (.route)) (wild : copies))
                      <> " meet"
                      <> ( if null rest
                             then ""
                             else " " <> listed (map (shown . (.route)) rest)
                         )
                      <> " at a node that is not written. "
                      <> name
                      <> " does not use a step without a label to choose "
                      <> "such a node. Write its label."
              _ ->
                "The step "
                  <> shown wild.route
                  <> " has no label and meets "
                  <> listed (map (shown . (.route)) others)
                  <> " at a node that is not written, and "
                  <> name
                  <> " does not use a step without a label to choose such a "
                  <> "node. If it means the same edge as another step into "
                  <> "the node, leave it out; otherwise write its label, or "
                  <> "write the node where the steps meet (/@N)."
      SeveralWildcards alternative steps ->
        let written = writtenSteps surface alternative
            specs = patternEdges alternative
            start s = lookup s.edge specs <&> \e -> (e.source, e.direction, e.matcher)
            describe = \case
              (Just i, _ : _ : _) ->
                writtenStep written i
                  <> " (copied into "
                  <> tshow (copiesOf written i)
                  <> " walks)"
              (_, step : _) -> shown step.route
              (_, []) -> ""
         in case grouped written steps of
              [(Just i, _)] ->
                copiedStep "" written i
                  <> ", so one alternative of this path has "
                  <> tshow (copiesOf written i)
                  <> " * or regex steps, and "
                  <> name
                  <> " builds a path with at most one. "
                  <> maybe "" joinAdvice (joined alternative written i)
                  <> (if isJust (joined alternative written i) then "write" else "Write")
                  <> " the labels you mean."
              groups ->
                let firsts = mapMaybe (start <=< (headMay . snd)) groups
                    couldBeOne =
                      or [a == b | (k, a) <- zip [1 :: Int ..] firsts, b <- drop k firsts]
                 in "This path has more than one * or regex step in one "
                      <> "alternative: "
                      <> listed (map describe groups)
                      <> ". "
                      <> name
                      <> " builds a path with at most one. Write the labels "
                      <> "you mean"
                      <> ( if couldBeOne
                             then
                               "; if steps from one node are meant to be "
                                 <> "one step, write it once, with a join "
                                 <> "after it for what continues from it, as "
                                 <> "in */@/(a & b) for */a & */b"
                             else ""
                         )
                      <> "."
      CircularSuppliers alternative requests ->
        let written = writtenSteps surface alternative
            single = \case
              Request [s] -> indexIn written s
              _ -> Nothing
            -- the written steps that several of the steps are copies of
            copied =
              [ i
              | (i, n) <- mapToList (Map.fromListWith (+) [(i, 1 :: Int) | Just i <- map single requests]),
                n > 1
              ]
            isCopy r = maybe False (`elem` copied) (single r)
            -- each request, but the copies of a written step once
            described =
              [ case single r of
                  Just i
                    | i `elem` copied ->
                        let copies = [request r' | r' <- requests, single r' == Just i]
                         in copiedInList written i
                              <> ( if length copies == copiesOf written i
                                     then ": "
                                     else ", among them "
                                 )
                              <> copyQuotes copies
                              <> ")"
                  _ -> request r
              | (k, r) <- zip [0 :: Int ..] requests,
                not (isCopy r) || all ((/= single r) . single) (take k requests)
              ]
         in case copied of
              [i]
                | all isCopy requests ->
                    copiedStep "" written i
                      <> ", and "
                      <> theCopies (copiesOf written i) (map request requests)
                      <> " could each follow an edge that another of them "
                      <> "creates, so "
                      <> name
                      <> " has no order to take them in. "
                      <> maybe "" joinAdvice (joined alternative written i)
                      <> (if isJust (joined alternative written i) then "write" else "Write")
                      <> " the node it should go to after it (/@N), or create "
                      <> "the walks with separate commands."
              _ ->
                let joins = any ((> 1) . length . (.steps)) requests
                    lone = any ((== 1) . length . (.steps)) requests
                 in "These steps could each follow an edge that another of "
                      <> "them creates, so "
                      <> name
                      <> " has no order to take them in: "
                      <> listed described
                      <> ". "
                      <> ( if joins && lone && null copied
                             then
                               "If a step means the same edge as a step into "
                                 <> "a node where steps meet, leave it out and "
                                 <> "write what follows it after that node, as "
                                 <> "in (a & c)/@/b for a/b & (a & c)/@; "
                                 <> "otherwise write"
                             else "Write"
                         )
                      <> " the node a step should go to (/@N after it), or create "
                      <> "them with separate commands."

-- | The possibilities of an ambiguous construction, each with the command
-- that creates just it where one could be written (the commands are in the
-- order of the possibilities).
renderChoiceError :: [Maybe Text] -> NonEmpty Residual -> Text
renderChoiceError commands rs =
  "This path can be created in "
    <> tshow (length rs)
    <> " ways; nothing was changed. To choose one, write @N after a step "
    <> "for the node it should go to, or !{@N} for nodes it should not, or "
    <> "keep one side of a +.\n"
    <> renderNumbered render (NE.zip rs (NE.fromList padded))
  where
    -- one per possibility; the list covers at most the shown ones
    padded = take (length rs) (commands <> replicate (length rs) Nothing)
    render (r, command) =
      renderResidual r <> "\n    " <> maybe unwritten ("use: " <>) command
    unwritten = "(no command was found that creates just this)"

-- | The first 'shownPossibilities' items, numbered, and how many more there
-- are.
renderNumbered :: (a -> Text) -> NonEmpty a -> Text
renderNumbered render rs =
  unlines $
    [ "  " <> tshow i <> ". " <> render r
    | (i, r) <- zip [1 :: Int ..] (take shownPossibilities (toList rs))
    ]
      <> [ "  ... and " <> tshow hidden <> " more"
         | let hidden = length rs - shownPossibilities,
           hidden > 0
         ]

shownPossibilities :: Int
shownPossibilities = 5

-- | Create the nodes and edges of a residual. Returns the binding of every
-- created node.
applyResidual ::
  (GraphMetadataEditing :> r, Labels :> r, FreshNID :> r) =>
  Residual ->
  Eff r (Map Binding NID)
applyResidual r = do
  -- only new nodes are created: a node with a written id never is
  created <- for [b | b@(Fresh _) <- toList r.patch.nodes] \b -> (b,) <$> freshNID
  let names = mapFromList created :: Map Binding NID
      concrete b = case b of
        Existing n -> n
        Fresh _ -> findWithDefault (error "applyResidual: unallocated") b names
  traverse_ (touchNode @LabelRef . snd) created
  for_ r.patch.edges \e -> do
    label <- labelToWrite e.transition
    insertEdge (Edge (concrete e.source) label (concrete e.sink))
  pure names

-- | The label that a typed one means for an edge to create out of a node (the
-- first argument)
labelOfTyped :: (Labels :> r, Error UserError :> r) => NID -> P.TypedLabel -> Eff r EdgeLabel
labelOfTyped source typed = do
  found <- labelsNamed typed
  case typed of
    P.ById _ n
      | null found ->
          throwError . OtherError $
            "there is no node " <> tshow n <> " to use as a label; nothing was changed (NoSuchLabel)"
    _ -> pure ()
  case labelToCreate (source == labelsNID) typed found of
    Known l -> pure l
    AmbiguousText t labels -> throwError (OtherError (renderAmbiguousLabel t labels))
    Missing _ -> error "a text is never without a label"

-- | 'labelOfTyped' for an edge that is about to be written
labelFromTyped :: (Labels :> r, Error UserError :> r) => NID -> P.TypedLabel -> Eff r LabelRef
labelFromTyped source = labelOfTyped source >=> labelToWrite

-- | The label of an edge that is about to be written, created if it is new
labelToWrite :: (Labels :> r) => EdgeLabel -> Eff r LabelRef
labelToWrite = \case
  OfGraph l -> pure (withoutInfo l)
  NewPlain t -> plainLabelFor t

-- | A suggested command, to be typed at the prompt's location (the first
-- argument): when the command ran elsewhere (inside @at@), it is prefixed
-- with @at \@N@.
atLocation :: NID -> NID -> Text -> Text
atLocation prompt cur command
  | prompt == cur = command
  | otherwise = "at " <> tshow cur <> " " <> command

-- | What a construction created: the new nodes, and how many edges.
data Constructed = Constructed {nodes :: Set NID, edges :: Int}

-- | Create what the path creates, if that is decided. The arguments are the
-- command's option @--max-repairs@; the prompt's location, for the
-- commands listed when it is not; the node it builds from; and what the
-- path had as typed, for what a refusal suggests.
constructPath ::
  (Constructing r) =>
  MaxRepairs ->
  NID ->
  NID ->
  AsTyped ->
  P.Path ->
  Eff r Constructed
constructPath =
  construct
    Construction
      { name = "mk",
        build = id,
        typed = Just,
        arguments = renderSurfacePath
      }

-- | Create what @p/""/\@target@ creates, as 'constructPath' does: the
-- arguments are as for 'constructPath', with @p@ its path, then the
-- target.
constructTag ::
  (Constructing r) =>
  MaxRepairs ->
  NID ->
  NID ->
  AsTyped ->
  P.Path ->
  NID ->
  Eff r Constructed
constructTag maxRepairs prompt cur asTyped p target =
  construct tag maxRepairs prompt cur asTyped p
  where
    tag =
      Construction
        { name = "tag",
          build,
          typed = \built -> do
            p' <- case built of
              q P.:/ P.Absolute t | t == target -> unlinked q
              _ -> Nothing
            -- so that a command shown with p' builds the same
            guard ((compilePath (build p')).alternatives == (compilePath built).alternatives)
            pure p',
          arguments = \q ->
            let t = renderSurfacePath q
             in (if ' ' `elem` t then "(" <> t <> ")" else t) <> " " <> tshow target
        }
    build q = q P.:/ P.Literal P.memberLabel P.:/ P.Absolute target
    -- the path before the edges into the target: a path whose routes are
    -- written out ('compileAlternatives') has them in each conjunct
    unlinked = \case
      q P.:/ P.Literal l | l == P.memberLabel -> Just q
      l P.:& r -> (P.:&) <$> unlinked l <*> unlinked r
      _ -> Nothing

-- | Create what the command builds from the path, if that is decided: the
-- arguments after the command are as for 'constructPath'.
construct ::
  (Constructing r) =>
  Construction ->
  MaxRepairs ->
  NID ->
  NID ->
  AsTyped ->
  P.Path ->
  Eff r Constructed
construct construction maxRepairs prompt cur asTyped p = do
  (planned, notes) <-
    needingOne OneNode (planConstruction construction maxRepairs prompt cur asTyped p)
  traverse_ warnText notes
  case planned of
    Nothing -> pure (Constructed mempty 0)
    Just r -> do
      unknownTextNotes construction r >>= traverse_ warnText
      created <- applyResidual r
      pure (Constructed (setFromList (toList created)) (length r.patch.edges))

-- | A note for each node from which a step creates an edge by its text, although
-- the node has labels there that may turn out to have that text
-- (docs/storage-sync-next/labels-and-system-nodes.md, "Label texts on a device")
unknownTextNotes ::
  (GraphMetadataReading :> r, Labels :> r) => Construction -> Residual -> Eff r [Text]
unknownTextNotes construction r = do
  makes <- bool " has made" " would make" <$> isDryRun
  fmap catMaybes . for (mapToList created) $ \((n, direction), texts) -> do
    unknown <- labelsOfUnknownText n
    there <-
      if null unknown then pure Nothing else getNodeEdges n direction (Just unknown)
    let labels = asSet . setFromList $ maybe [] (map (.transition) . toList . connects) there
        connects node = case direction of
          Out -> node.outgoing
          In -> node.incoming
        (count, known, whichText)
          | length labels == 1 = ("1 label", " has no known text", "its text")
          | otherwise = (tshow (length labels) <> " labels", " have no known texts", "one of them")
    pure . justIfTrue (not (null labels)) $
      count
        <> " on the edges of "
        <> tshow n
        <> known
        <> " (label-text-unknown). If "
        <> whichText
        <> " turns out to be "
        <> intercalate " or " (map tshow (toList texts))
        <> ", "
        <> construction.name
        <> makes
        <> " a second edge with that text"
  where
    created =
      Map.fromListWith (<>) $
        [ ((n, hop.direction), singletonSet text)
        | route <- toList r.patternPath.routes,
          (start, hop) <- zip (route.root : map (.target) route.hops) route.hops,
          Just source@(Existing n) <- [lookup start r.sigma],
          Just target <- [lookup hop.target r.sigma],
          Just label <- [lookup hop.edge r.labels],
          let edge = case hop.direction of
                Out -> Edge source label target
                In -> Edge target label source,
          edge `member` r.patch.edges,
          Just text <- [plainText label]
        ] ::
        Map (NID, Direction) (Set Text)
    plainText = \case
      NewPlain text -> Just text
      OfGraph l -> guard (isPlain l) *> shownText l

-- * Editing selected edges

-- | The concrete versions of route 0 over every alternative.
selectedConcreteRoutes :: [Resolution] -> [ConcreteRoute]
selectedConcreteRoutes = ordNub . concatMap selectedRoutes

lastEdgeOf :: ConcreteRoute -> Maybe (Edge KnownLabel, ConcreteHop)
lastEdgeOf r = case reverse r.hops of
  h : before : _ -> Just (concreteEdge before.target h, h)
  [h] -> Just (concreteEdge r.root h, h)
  [] -> Nothing

-- | The last edge of every selected route, each once
selectedLastEdges ::
  (Error UserError :> r) =>
  Text -> Text -> [Resolution] -> Eff r [(Edge KnownLabel, ConcreteHop)]
selectedLastEdges command does rs =
  ordNub . concat <$> for rs \r -> case selectedLastHops r of
    Nothing -> throwError (OtherError (noEdgeSelected command does))
    Just hops -> pure [(concreteEdge origin h, h) | (origin, h) <- hops]

-- | The destination of a rename: how many nodes its path before the final
-- label may resolve to
data UnderParents = UnderOne ForOne | UnderAll P.Path

-- | Rename (or clone) the last edge of the single selected route to the
-- destination: its prefix must exist, and its final literal label may be
-- new. Everything is planned before the original edge is deleted.
relabelPath ::
  (PathReading r, GraphMetadataEditing :> r, Error UserError :> r) =>
  Bool ->
  NID ->
  ForOne ->
  UnderParents ->
  Eff r ()
relabelPath removeOriginal cur source destination = do
  rs <- resolvingOne OneEdge source (resolveCommandQuery cur)
  let command = if removeOriginal then "rn" else "cl"
  -- routes that differ only in which twins label their edges are one
  (selected, twins) <- case NE.groupAllWith readsAs (selectedConcreteRoutes rs) of
    [single :| same] -> pure (single, same)
    [] ->
      throwError . OtherError $
        command
          <> " needs its first path to select one edge, but the path matched "
          <> "nothing; nothing was changed. (NoSourceEdge)"
    routes ->
      throwError . OtherError $
        command
          <> " needs its first path to select one edge, but it selects "
          <> tshow (length routes)
          <> ", one for each way the path matched; nothing was changed. "
          <> "Write @N after a step for the node it should go to, so that "
          <> "the path matches one way. (SeveralSourceEdges)"
  (original, hop) <-
    lastEdgeOf selected
      `onNothing` throwError
        ( OtherError
            (noEdgeSelected command (if removeOriginal then "renames" else "copies"))
        )
  let edgesTo q = prospectiveEdges command cur q hop.target
  (edges, needsOne) <- case destination of
    UnderOne q -> (,True) <$> resolvingOne OneNode q edgesTo
    UnderAll q -> (,False) <$> edgesTo q
  when (null edges)
    $ throwError . OtherError
    $ command
      <> " found no node to put the new edge under: the path of its "
      <> "destination before the last label reaches no node, or a node "
      <> "test after that label fails; nothing was changed. "
      <> "(NoDestinationParent)"
  when (needsOne && length edges > 1)
    $ throwError . OtherError
    $ renderSeveralParents command (keys edges)
  -- a destination that is the original stays as it is: adding it again would
  -- undo a concurrent removal. The others are added also when they are there
  -- already, so that a concurrent removal of them can't lose the connection
  -- (docs/storage-sync-next/commands-that-rearrange-facts.md).
  let originals = ordNub (original : mapMaybe (fmap fst . lastEdgeOf) twins)
      isOriginal d o = case d.edge.transition of
        OfGraph l
          | d.isText -> on (==) (fmap twinKey) o (l <$ d.edge)
          | otherwise -> o == (l <$ d.edge)
        NewPlain _ -> False
      new = [d.edge | d <- toList edges, not (any (isOriginal d) originals)]
  when removeOriginal
    $ for_ (filter (\o -> not (any (`isOriginal` o) edges)) originals)
    $ deleteEdge . fmap withoutInfo
  for_ new $ traverse labelToWrite >=> insertEdge
  where
    readsAs route =
      (route.root, [(h.direction, twinKey h.label, h.target) | h <- route.hops])

-- | The error of a command that edits the edge which the first walk of its
-- path ends in, when that walk has no step: the command's name and what it
-- does with the edge (@renames@).
noEdgeSelected :: Text -> Text -> Text
noEdgeSelected command does =
  command
    <> " "
    <> does
    <> " the edge that the first walk of its path ends in, but that walk has "
    <> "no step, as in (@ & a); nothing was changed. Put the side with the "
    <> "edge first. (NoEdgeSelected)"

renderSeveralParents :: Text -> [NID] -> Text
renderSeveralParents command ps =
  "The "
    <> command
    <> " destination's path before its final label resolves to "
    <> tshow (length ps)
    <> " parent nodes ("
    <> intercalate ", " (map tshow ps)
    <> "); nothing was changed. Pin one with /@N before the final label, "
    <> "or use "
    <> command
    <> " --all-parents to create the edge under each. (SeveralParents)"

-- | An edge for a rename to make, and whether its label was typed as a text,
-- which means any of its twins
data Destination = Destination {edge :: Edge EdgeLabel, isText :: Bool}
  deriving stock (Eq, Ord, Generic)

-- | Resolve @destination/\@endpoint@ where the last hop of route 0 need not
-- exist yet: drop that pattern edge and connect the node before it. Returns
-- the edge to create keyed by that parent node.
prospectiveEdges ::
  (PathReading r, Error UserError :> r) =>
  -- | the command, for what is said
  Text ->
  NID ->
  P.Path ->
  NID ->
  Eff r (Map NID Destination)
prospectiveEdges command cur destination endpoint = do
  let q = compilePath (destination P.:/ P.Absolute endpoint)
  perAlternative <- for (toList q.alternatives) $ \p -> do
    let r0 :| rest = p.routes
    lastHop <-
      lastMay r0.hops
        `onNothing` throwError
          ( OtherError $
              "The destination of "
                <> command
                <> " has no last label to give the edge: its first walk has "
                <> "no step; nothing was changed. Write the new label last. "
                <> "(NoDestinationLabel)"
          )
    typed <- case lastHop.matcher of
      MLiteral t -> pure t
      _ ->
        throwError . OtherError $
          "The destination of "
            <> command
            <> " must end in a literal label, the label of the new edge, "
            <> "not in * or a regex; nothing was changed. "
            <> "(DestinationLabelNotLiteral)"
    let dropLast rt = case lastMay rt.hops of
          Just h | h.edge == lastHop.edge -> Route rt.root (initEx rt.hops)
          _ -> rt
        truncated = PatternPath p.tests (fmap dropLast (r0 :| rest))
    rs <- (.resolutions) <$> resolveQuery cur (PathQuery (singletonSet truncated))
    let isText = case typed of
          P.ByText _ -> True
          P.ById _ _ -> False
    mapFromList <$> for (map endOf (selectedConcreteRoutes rs)) \parent -> do
      let (source, sink) = case lastHop.direction of
            Out -> (parent, endpoint)
            In -> (endpoint, parent)
      label <- labelOfTyped source typed
      pure (parent, Destination {edge = Edge source label sink, isText})
  case ordNub (filter (not . null) perAlternative) of
    [] -> pure mempty
    [edges] -> pure edges
    _ ->
      throwError . OtherError $
        "The destination of "
          <> command
          <> " would make different edges through different alternatives "
          <> "(sides of a union, or nodes of a %targets(…)); choose one. "
          <> "Nothing was changed. (SeveralDestinations)"

-- | Relocate the traversal parent of each selected last edge. For an
-- incoming traversal this is the edge's target in the stored graph.
-- Returns the selected edges: none means the source matched nothing, so
-- nothing was done.
relocateSelectedEdges ::
  (PathReading r, GraphMetadataEditing :> r, Error UserError :> r) =>
  Bool ->
  NID ->
  NID ->
  P.Path ->
  Eff r [Edge KnownLabel]
relocateSelectedEdges removeOriginal cur destination source = do
  rs <- resolveCommandQuery cur source
  edges <-
    if removeOriginal
      then selectedLastEdges "mv" "moves" rs
      else selectedLastEdges "cp" "copies" rs
  let moves =
        [ ( original,
            case hop.direction of
              Out -> Edge destination original.transition original.sink
              In -> Edge original.source original.transition destination
          )
        | (original, hop) <- edges
        ]
      -- as for a rename: an edge that ends where it was stays, and the others are
      -- added also when they are there already, even if they were selected too
      written = setFromList . map (fmap withoutInfo) :: [Edge KnownLabel] -> Set (Edge LabelRef)
      originals = written (map fst moves)
      moved = written (map snd moves)
  when removeOriginal $ traverse_ deleteEdge (originals `difference` moved)
  traverse_ insertEdge (written [new | (old, new) <- moves, old /= new])
  pure (map fst moves)

moveSelectedEdges ::
  (PathReading r, GraphMetadataEditing :> r, Error UserError :> r) =>
  NID -> NID -> P.Path -> Eff r [Edge KnownLabel]
moveSelectedEdges = relocateSelectedEdges True

copySelectedEdges ::
  (PathReading r, GraphMetadataEditing :> r, Error UserError :> r) =>
  NID -> NID -> P.Path -> Eff r [Edge KnownLabel]
copySelectedEdges = relocateSelectedEdges False

-- | The last edge of every selected route: what @rm@ deletes. None means
-- the path matched nothing.
edgesToRemove ::
  (PathReading r, Error UserError :> r) =>
  NID ->
  P.Path ->
  Eff r [Edge KnownLabel]
edgesToRemove cur p = do
  rs <- resolveCommandQuery cur p
  -- (a walk may take an edge forwards and another one backwards)
  ordNub . map fst <$> selectedLastEdges "rm" "deletes" rs

-- | Delete the last edge of every selected route. Returns the selected
-- edges: none means the path matched nothing, so nothing was done.
removeSelectedEdges ::
  (PathReading r, GraphMetadataEditing :> r, Error UserError :> r) =>
  NID ->
  P.Path ->
  Eff r [Edge KnownLabel]
removeSelectedEdges cur p = do
  edges <- edgesToRemove cur p
  traverse_ (deleteEdge . fmap withoutInfo) edges
  pure edges

-- | How many nodes completing a path reads: what takes about half a second at
-- most, also from node files. Each step of the path can go on from a quarter of
-- those that are left, and from all that are read already: from at least one,
-- so a path of very many steps reads more.
completionReads :: Int
completionReads = 1000

-- | How many edges, nodes that they lead to and pairs of edges completing a
-- path goes through, for each node that it may read
stepsForRead :: Int
stepsForRead = 200

-- | How far the search for labels may go
data Search = Search
  { readsLeft :: Int,
    stepsLeft :: Int,
    -- | the labels of a node that can begin as those asked for do
    beginning :: Map NID (Set LabelRef)
  }
  deriving stock (Generic)

-- | A pattern that is searched for
data Searched = Searched
  { start :: NID,
    -- | the edges whose labels or nodes are asked for
    asked :: Set EdgeId,
    path :: PatternPath,
    candidates :: Map VarId (Set NID),
    graph :: Lookup
  }

-- | The labels that a walk of a path can have here: all of them unless it reaches
-- more nodes than are read, given how many that are, or very many edges. The path
-- may go on, so walks needn't meet after the label, and others needn't have the
-- same one: in @(a & b)/(c | d)@ the @a@ walk may take the @c@ and the @b@ walk the
-- @d@. Labels that aren't shown by a text which begins with the one given can be
-- left out.
completionTransitions ::
  (PathReading r) => Int -> NID -> Here P.Path -> Text -> Eff r [P.TypedLabel]
completionTransitions reads cur here begun = flip S.evalStateT mempty . flip S.evalStateT (Search reads (stepsForRead * reads) mempty) $ do
  let move ns p = do
        found <- searching "" ns [(lastEdges q, q) | q <- toList (queryPath p).alternatives]
        ends <- for found \s -> foldMap (maybe (endOfAll s) singletonSet) <$> answersIn snd s
        toRead (fold ends)
      -- all routes of a query end at one vertex
      endOfAll s = candidateNodes s.candidates s.start (routeEnd (NE.head s.path.routes))
      lastEdges q = setFromList [h.edge | r <- toList q.routes, Just h <- [lastMay r.hops]]
  starts <- foldM move (singletonSet cur) here.moves
  found <- searching begun starts (concatMap withAnyLabel (toList whole.alternatives))
  let labels =
        sortOn listingOrder . ordNub $
          [ l
          | s <- found,
            (e, spec) <- mapToList (patternEdges s.path),
            e `member` s.asked,
            (_, (l, _)) <- candidateSteps s.candidates s.graph s.start spec
          ]
      -- twins are written alike
      written = typedIn labels
  offered <- fold <$> traverse (answersIn (written . fst)) found
  pure (filter ((`member` offered) . Just) (ordNub (map written labels)))
  where
    -- with a label that stands for any
    whole = compilePath (filled here (P.Literal placeholder))
    placeholder = P.ById (Just "the label to complete") nilNID
    withAnyLabel q =
      [ (singletonSet e, walksFor e q & #routes . traverse . #hops . traverse . #matcher . filtered (== MLiteral placeholder) .~ MWild)
      | (e, spec) <- mapToList (patternEdges q),
        spec.matcher == MLiteral placeholder
      ]
    -- the walks with this edge for the label, and what those that meet them have
    -- before their own
    walksFor e q =
      let hasIt r = any ((== e) . (.edge)) r.hops
          (having, others) = NE.partition hasIt q.routes
          before r = r & #hops %~ takeWhile ((/= MLiteral placeholder) . (.matcher))
          vars r = setFromList [v | Var v <- r.root : map (.target) r.hops] :: Set VarId
          meeting seen rs = case partition (any (`member` seen) . vars) rs of
            ([], _) -> []
            (near, far) -> near <> meeting (seen <> foldMap vars near) far
          routes = having <> meeting (foldMap vars having) (map before others)
          kept = setFromList (concat [r.root : map (.target) r.hops | r <- routes]) :: Set PVertex
       in q {tests = Map.restrictKeys q.tests kept, routes = fromMaybe q.routes (NE.nonEmpty routes)}
    searching beginning starts qs =
      catMaybes
        <$> sequenceA
          [ fmap (uncurry (Searched n asked q)) <$> loadPattern (reading (labelsRead beginning asked q)) n q
          | n <- toList starts,
            (asked, q) <- qs
          ]
    answersIn answer s = answers takeOf s.asked answer s.candidates s.graph s.start s.path
    -- which labels of a node are read where a step takes any: if only the steps
    -- asked for do, the others needn't be known. Knowing them takes too long
    -- at a node with tens of thousands of edges. But if the path goes on from
    -- where those steps end, the nodes that the other labels lead to are read
    -- too, and which nodes later steps may still read depends on what was read.
    labelsRead beginning asked q n
      | null beginning || any (\s -> takesAny s || s.source `member` ends) others = pure Nothing
      | otherwise =
          S.gets (lookup n . (.beginning)) >>= \case
            Just ls -> pure (Just ls)
            Nothing -> do
              ls <- lift (lift (labelsBeginning beginning n))
              S.modify' \s -> s {beginning = insertMap n ls s.beginning}
              pure (Just ls)
      where
        steps = patternEdges q
        others = Map.withoutKeys steps asked
        ends = setFromList (map (.target) (toList (Map.restrictKeys steps asked))) :: Set PVertex
    takesAny spec = case spec.matcher of
      MLiteral _ -> False
      _ -> True
    reading ofAny =
      GraphReader
        { readEdges = \n direction labels -> do
            wanted <- maybe (ofAny n) (pure . Just) labels
            lift (graphReader.readEdges n direction wanted),
          readNamed = lift . graphReader.readNamed,
          untested = \setting -> lift . graphReader.untested setting,
          lookedAt = \goesOn ns ->
            (if goesOn then toRead else pure) . setFromList =<< takeOf (toList ns)
        }
    takeOf :: (Monad m) => [x] -> S.StateT Search m [x]
    takeOf xs = do
      taken <- S.gets ((`take` xs) . (.stepsLeft))
      S.modify' \s -> s {stepsLeft = s.stepsLeft - length taken}
      pure taken
    toRead ns = do
      known <- lift (S.gets Map.keysSet)
      (taken, others) <- S.gets \s -> Set.splitAt (max 1 (s.readsLeft `div` 4)) (ns `difference` known)
      S.modify' \s -> s {readsLeft = s.readsLeft - length taken}
      pure (ns `difference` others)

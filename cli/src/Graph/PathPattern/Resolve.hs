-- | Resolve route patterns against the graph (docs/path-route-ir.md, Resolution).
--
-- Resolution has an effectful load phase, which propagates candidate sets
-- from the bound vertices and reads of each node the edges it needs, and a
-- pure matching phase over the loaded nodes.
module Graph.PathPattern.Resolve
  ( ResolvedPath (..),
    describeResolvedPath,
    resolveQuery,
    resolvePath,
    graphReader,
    loadPattern,
  )
where

import Control.Monad.State.Strict qualified as S
import Data.Map.Strict qualified as Map
import Graph.GraphMetadataEditing
import Graph.Labels
import Models.Common
import Models.Label
import Models.NID
import Models.Path.Simple (Path)
import Models.PathPattern
import Models.PathPattern.Compile
import Models.PathPattern.Match
import Models.PathPattern.Residuate (renderMatcher)
import MyPrelude

data ResolvedPath = ResolvedPath
  { -- | one per matching alternative, ordered by smallest witness
    resolutions :: [Resolution],
    -- | those that the path names or an edge leads to
    nonexistentNodes :: Set NID
  }
  deriving stock (Eq, Show, Generic)

resolvePath ::
  (LabelledReading r, HasCallStack) =>
  NID ->
  Path ->
  Eff r ResolvedPath
resolvePath cur = resolveQuery cur . compilePath

-- | The nodes and edges that several alternatives need are read once.
resolveQuery ::
  (LabelledReading r, HasCallStack) =>
  NID ->
  PathQuery ->
  Eff r ResolvedPath
resolveQuery cur q = do
  (found, nodes) <- flip S.runStateT mempty $ for (toList q.alternatives) \p -> do
    loaded <- loadPattern graphReader cur p
    pure do
      (candidates, graph) <- loaded
      matchPatternWithin candidates graph (Just cur) p
  pure
    ResolvedPath
      { resolutions = sortOn firstWitnessKey (catMaybes found),
        nonexistentNodes = Map.keysSet (Map.filter isNothing nodes)
      }

-- | Reads the graph with what is known of its labels. The nodes and edges that
-- it read are kept; what a text finds is asked each time.
graphReader ::
  (LabelledReading r) => GraphReader (S.StateT (Map NID (Maybe NodeRead)) (Eff r))
graphReader =
  readingOnce
    GraphReader
      { readEdges = \nid direction labels ->
          getNodeEdges nid direction labels >>= knowingLabels,
        readNamed = labelsNamed,
        untested = textsNotRead,
        lookedAt = \_ -> pure
      }

-- * Description

-- | What a query resolved to, for @resolve@: each alternative that matched,
-- in the order that commands take them, with its routes, the solutions of
-- each of its components and its targets; then the alternatives that
-- matched nothing, and the nodes that resolving found missing. Pattern
-- edges are numbered as @e0@, @e1@, …, the label that a solution took for an
-- edge shown only where the pattern does not spell it out. Long lists are
-- cut short at 'shownAtMost'.
describeResolvedPath :: PathQuery -> ResolvedPath -> Text
describeResolvedPath q rp =
  intercalate "\n" $
    concat (zipWith matched [1 ..] rp.resolutions)
      <> concat (zipWith unmatched [length rp.resolutions + 1 ..] missed)
      <> [ "nonexistent nodes: " <> nodeList (toList rp.nonexistentNodes)
         | not (null rp.nonexistentNodes)
         ]
  where
    total = length q.alternatives
    missed =
      [ p
      | p <- toList q.alternatives,
        p `notElem` map (.patternPath) rp.resolutions
      ]
    heading i what =
      "alternative "
        <> tshow (i :: Int)
        <> " of "
        <> tshow total
        <> ": "
        <> what
    matched i r =
      heading i (maybe "matched" (\c -> "matched at " <> nshow c) r.current)
        : map ("  " <>) (describePattern r.patternPath)
          <> concat (zipWith (describeComponent p) [1 ..] r.components)
          <> ["  " <> describeOutcome r]
      where
        p = r.patternPath
    unmatched i p =
      heading i "no match" : map ("  " <>) (describePattern p)

describePattern :: PatternPath -> [Text]
describePattern p =
  zipWith (<>) ("" : repeat "& ") (map renderRoute (toList p.routes))
    <> [ "where " <> intercalate ", " (map renderTest (mapToList p.tests))
       | not (null p.tests)
       ]
  where
    renderRoute rt = nshow rt.root <> concatMap renderHop rt.hops
    renderHop h =
      let e = renderEdgeId h.edge <> " " <> renderMatcher h.matcher
       in case h.direction of
            Out -> " -" <> e <> "-> " <> nshow h.target
            In -> " <-" <> e <> "- " <> nshow h.target
    renderTest (v, t) =
      nshow v <> case t of
        Exactly n -> " is " <> nshow n
        Except ns -> " is not " <> intercalate " or " (map nshow (toList ns))

describeComponent :: PatternPath -> Int -> (Component, [Partial]) -> [Text]
describeComponent p i (c, partials) =
  ( "  component "
      <> tshow i
      <> ": "
      <> variables
      <> "edges "
      <> intercalate ", " (map renderEdgeId c.edges)
      <> ": "
      <> counted (length partials) "solution"
  )
    : map ("    " <>) (shortened (map renderPartial partials))
  where
    variables
      | null c.vars = ""
      | otherwise =
          "variables "
            <> intercalate ", " (map (nshow . Var) (toList c.vars))
            <> "; "
    -- the labels that the pattern does not already say
    unspelled =
      setFromList
        [ e
        | e <- c.edges,
          Just spec <- [lookup e (patternEdges p)],
          not (literal spec.matcher)
        ]
    literal = \case
      MLiteral _ -> True
      _ -> False
    renderPartial part =
      intercalate ", " $
        [nshow (Var v) <> " = " <> nshow n | (v, n) <- mapToList part.nodes]
          <> [ renderEdgeId e <> " = " <> renderKnownLabel l
             | (e, l) <- mapToList part.labels,
               e `member` (unspelled :: Set EdgeId)
             ]
          <> ["the edge exists" | null part.nodes && null unspelled]

describeOutcome :: Resolution -> Text
describeOutcome r =
  counted (product (map (length . snd) r.components)) "witness"
    <> "; targets: "
    <> nodeList (toList (targets r))

renderEdgeId :: EdgeId -> Text
renderEdgeId (EdgeId e) = "e" <> tshow e

counted :: Int -> Text -> Text
counted n thing = tshow n <> " " <> thing <> if n == 1 then "" else plural
  where
    plural = if "s" `isSuffixOf` thing then "es" else "s"

nodeList :: [NID] -> Text
nodeList = intercalate ", " . shortened . map nshow

-- | At most 'shownAtMost' items, and how many more there are.
shortened :: [Text] -> [Text]
shortened xs = case drop shownAtMost xs of
  [] -> xs
  rest -> take shownAtMost xs <> ["… and " <> tshow (length rest) <> " more"]

shownAtMost :: Int
shownAtMost = 20

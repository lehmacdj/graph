-- | Merging nodes in a graph of the design to build: every node but one, the
-- survivor, becomes a stub that redirects to it
-- (docs/storage-sync-next/commands-that-rearrange-facts.md, "`mg`").
module DAL.Log.Merge
  ( redirectsOf,
    isReappeared,
    planMerge,
    mergeNodes,
  )
where

import DAL.Log.Database
import DAL.Log.Labels
import DAL.Log.Operation
import DAL.Log.Store
import DAL.Log.Versions
import DAL.SQLite.Database (Connection)
import Error.UserError
import Graph.Labels (MergePlan (..), Merging (..))
import Graph.Stubs
import Graph.SystemNodes.Shared
import Models.Edge
import Models.NID
import MyPrelude

-- | Whether the node is a stub that has anything besides its one redirect:
-- mostly something that another device added while it was merged
isReappeared :: Connection -> NID -> IO Bool
isReappeared conn n =
  redirectsOf conn n >>= \case
    [] -> pure False
    [survivor] -> do
      edges <- touching conn (singletonSet n)
      content <- nodeData conn n
      pure (edges /= singletonSet (redirect n survivor) || content /= NoData)
    _ -> pure True

redirect :: NID -> NID -> Edge NID
redirect n = Edge n mergedIntoNID

-- | The edges that have one of the nodes in any place
touching :: Connection -> Set NID -> IO (Set (Edge NID))
touching conn nodes =
  setFromList . concat . concat
    <$> for (toList nodes) \n -> for [minBound .. maxBound] \place -> edgesOf conn place n

-- | The edges of nodes to merge that the survivor gets a copy of. Neither the
-- redirects of the nodes nor what makes a merged label a plain one are.
copied :: Set NID -> Set NID -> Set (Edge NID) -> [Edge NID]
copied nodes merged edges =
  [ e
  | e <- toList edges,
    not (e.transition == mergedIntoNID && e.source `member` nodes),
    any (`member` merged) [e.source, e.transition, e.sink],
    not (e.transition `member` merged && e == membership e.transition)
  ]

planMerge :: Transaction -> Merging -> IO MergePlan
planMerge tx m = do
  survivor <- case filter (`member` fixedNodes) (toList m.nodes) of
    [] -> pure (minimumEx m.nodes)
    [n]
      | maybe True (== n) m.kept -> pure n
      | otherwise ->
          refuse $
            "the data of a system node can't be changed, and "
              <> m.describe n
              <> ", which is one, survives the merge (system-node-data)"
    several ->
      refuse $
        "mg can't merge a system node away (system-node), and more than one of"
          <> " the nodes is one: "
          <> named several
  redirects <-
    filter (\(a, b) -> a /= b) . concat
      <$> for (toList m.nodes) \n -> map (n,) <$> redirectsOf conn n
  for_ (ordNub (map fst redirects)) \stub -> do
    leads <- everySurvivor (redirectsOf conn) stub
    when (null (deleteSet stub leads `intersect` m.nodes)) $
      let into = intercalate " and " [tshow b | (a, b) <- redirects, a == stub]
       in refuse $
            tshow stub
              <> " was merged into "
              <> into
              <> "; add "
              <> into
              <> " to this merge, or finish that merge first (already-merged)"
  -- fails for data in conflict
  contents <- for (toList m.nodes) \n ->
    (n,)
      <$> nodeContent tx n `catch` \case
        -- the id of a stub means its survivor
        OtherError conflict
          | Just (_, into) <- find ((== n) . fst) redirects ->
              refuse $
                conflict
                  <> "\n"
                  <> tshow n
                  <> " was merged into "
                  <> tshow into
                  <> "; go to it with `cd "
                  <> tshow into
                  <> "/~*"
                  <> tshow mergedIntoNID
                  <> "`"
        err -> throwIO err
  -- empty data counts as none
  let withData = [n | (n, Content _ size _) <- contents, size > 0]
      hashes = asSet (setFromList [digest | (_, Content digest _ _) <- contents])
      merged = deleteSet survivor m.nodes
  plain <- filterM (isPlainLabel conn) (toList m.nodes)
  let areTwins =
        length plain == length m.nodes
          && length hashes == 1
          && all ((/= Deleted) . snd) contents
  unless (null plain || areTwins) do
    let others = filter (`notElem` plain) (toList m.nodes)
        plainHashes =
          asSet . setFromList $ [contentHashOf c | (n, c) <- contents, n `elem` plain]
        areStubs = all (`elem` map fst redirects) others
    -- a stub of a plain label is no plain label any more
    unless (areStubs && survivor `elem` plain && length plainHashes == 1) . refuse $
      "a plain label can only be merged with plain labels that have the same"
        <> " text (merge-plain-label): "
        <> named (toList m.nodes)
        <> "; to give edges a label with another text, use rn"
  dataFrom <- case m.kept of
    Just _
      | areTwins ->
          refuse $
            "the nodes are plain labels with the same text, so there is no data"
              <> " to choose with --keep (keep-of-twins)"
    Just n
      -- empty data can be named
      | (n, Deleted) `elem` contents ->
          refuse $ m.describe n <> " has no data to keep (keep-without-data)"
      | otherwise -> pure (Just n)
    Nothing -> case withData of
      _ | areTwins -> pure Nothing
      [] -> pure Nothing
      [n]
        | n == survivor -> pure Nothing
        | survivor `member` fixedNodes ->
            refuse $
              m.describe n
                <> " has data, and the node that survives, "
                <> m.describe survivor
                <> ", is a system node, whose data can't be changed"
                <> " (system-node-data)"
        | otherwise -> pure (Just n)
      first' : _ ->
        refuse $
          "mg would discard data: more than one of the nodes has data"
            <> " (merge-discards-data)\nnodes with data: "
            <> named withData
            <> "\nmark the node whose data to keep with --keep, e.g. "
            <> m.keeping first'
            <> "\n(the others' data is discarded)"
  edges <- touching conn merged
  pure
    MergePlan
      { survivor,
        merged,
        dataFrom,
        discarded = [n | isJust dataFrom, n <- withData, Just n /= dataFrom],
        dropped = [r | r@(_, b) <- redirects, b `notMember` m.nodes],
        copies = length (copied m.nodes merged edges)
      }
  where
    conn = connection tx
    refuse :: Text -> IO a
    refuse = throwIO . OtherError
    named = intercalate ", " . map m.describe
    contentHashOf = \case
      Content digest _ _ -> Just digest
      Deleted -> Nothing

-- | Do what was planned, in the transaction that planned it. What is copied is
-- added also if the survivor has it, so that a concurrent removal there doesn't
-- lose it from both nodes.
mergeNodes :: Transaction -> MergePlan -> IO ()
mergeNodes tx plan = do
  edges <- touching conn plan.merged
  givenUp <- redirectsOf conn plan.survivor
  let moved n = if n `member` plan.merged then plan.survivor else n
      copies = [Edge (moved s) (moved l) (moved o) | Edge s l o <- copied nodes plan.merged edges]
      stubs = [redirect n plan.survivor | n <- toList plan.merged]
      removed =
        toList edges <> map (redirect plan.survivor) givenUp
  content <- traverse (nodeContent tx) plan.dataFrom
  created <- for (toList plan.merged) \n -> (>>= (.created)) <$> nodeTimes conn n
  traverse_ (insertEdge tx) (asSet (setFromList copies))
  -- a redirect that is there already is written again
  traverse_ (insertEdge tx) stubs
  traverse_ (restateData tx plan.survivor) content
  for_ (ordNub removed) \e -> unless (e `elem` stubs) (removeEdge tx e)
  for_ plan.merged \n -> do
    setData tx n Deleted
    removeNodeTags tx n
  -- the survivor is as old as the oldest of them
  for_ (minimumMay (catMaybes created)) $ addNode tx plan.survivor . Just
  where
    conn = connection tx
    nodes = insertSet plan.survivor plan.merged

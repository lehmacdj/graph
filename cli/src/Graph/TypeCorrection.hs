-- | Types that a node's data no longer fits: correcting them when a command sets
-- the data, and listing those that nothing corrected
-- (docs/storage-sync-next/imports-types-and-migration.md, "When a file changes")
module Graph.TypeCorrection
  ( Examined,
    examined,
    correctingTypes,
    MisfitTypes (..),
    typedFiles,
    misfitTypes,
    describeMisfit,
  )
where

import DAL.Log.Operation (contentHash)
import Data.Map.Strict qualified as Map
import Effect.IOWrapper.Echo
import Effect.IOWrapper.FileTypeOracle
import Effectful.State.Dynamic (evalStateLocal, get)
import Error.UserError
import Error.Warn
import Graph.Dualizeable
import Graph.FreshNID
import Graph.GraphEditing (HasGraph)
import Graph.GraphMetadataEditing
import Graph.Labels
import Graph.SystemNodes
import Graph.TypeTree
import Graph.Types
import Graph.Versions (DataContent (..))
import Models.Connect
import Models.ContentType (Evidence)
import Models.Edge
import Models.FileData
import Models.FileTypes (knownType)
import Models.Label
import Models.MimeType
import Models.NID
import Models.Node (Direction (..))
import Models.Path (memberLabel)
import Models.Path.Parse (renderLabel)
import MyPrelude

-- | What contents show of their types, by their hashes. It has only contents
-- that are on this device.
type Examined = Map ByteString Evidence

-- | Ask that before the transaction: 'correctingTypes' looks up the contents that
-- the node really has then.
examined :: (FileTypeOracle :> r) => [Either ByteString FileData] -> Eff r Examined
examined contents = do
  -- without names, since only the content counts
  found <- examineContents (map (([],) . fmap (.path)) contents)
  pure $ mapFromList [(either contentHash (.digest) content, e) | (content, Just e) <- zip contents found]

-- | Run what sets the data of these nodes, in a transaction, and correct the
-- types that fitted the old data and that the new data contradicts. If the data
-- is a copy of another node's, that node is given too: its types are used then.
-- If nothing is known of the old data, this only warns.
correctingTypes ::
  ( Members [FreshNID, Labels, Dualizeable, Echo, Warn UserError, IOE] r,
    HasGraph LabelRef r
  ) =>
  Examined ->
  [(NID, Maybe NID)] ->
  Eff r a ->
  Eff r a
correctingTypes known nodes action
  | null known = action
  | otherwise = do
      (tree, before) <- withoutDualizing do
        tree <- typeTree
        fmap (tree,) . for nodes $ \(n, source) -> do
          untyped <- isUntyped n
          types <- if untyped then pure [] else typesOf tree n
          (n,types,,) <$> hashesOf n <*> maybe (pure []) (typesOf tree) source
      result <- action
      withoutDualizing . evalStateLocal tree . for_ before $ \(n, types, old, ofSource) -> do
        new <- hashesOf n
        case new of
          [Just newHash]
            | new /= old,
              Just e <- lookup newHash known,
              wrong@(_ : _) <- filter (contradicts tree e) types ->
                case old of
                  [Just oldHash] | Just e' <- lookup oldHash known -> do
                    -- the others were set by the user
                    let fitted = filter (not . contradicts tree e') wrong
                    unless (null fitted) $
                      replaceTypes n e types fitted (filter (not . contradicts tree e) ofSource)
                  _ -> warnText (describeUncorrected tree (MisfitTypes n types wrong e))
          -- no data, a conflict, or data that isn't on this device
          _ -> pure ()
      pure result
  where
    hashesOf n = map (.hash) <$> getDataContents n
    replaceTypes n e types wrong ofSource = do
      tree <- get
      let found = fst (findType tree e)
      new <- case ofSource of
        [] -> singleton <$> either nodeOfType pure found
        _ -> pure ofSource
      let isThere t = if null ofSource then hasFoundType tree found types else t `elem` types
      for_ (filter (not . isThere) new) \t ->
        insertEdge (Edge t (labelRef memberLabelNID) n)
      member' <- mapSet labelRef <$> findLabels memberLabel
      edges <- edgesOn In n (Just member')
      for_ [e' | e' <- edges, e'.node `elem` wrong] \e' ->
        deleteEdge (Edge e'.node e'.transition n)
      tree' <- get
      let named = intercalate ", " . map (describeType tree')
      echo
        . unpack
        $ "type changed: "
          <> named wrong
          <> " → "
          <> named new
          <> " ("
          <> tshow n
          <> ")"

-- | A file with types that its data contradicts
data MisfitTypes = MisfitTypes
  { node :: NID,
    stored :: [NID],
    wrong :: [NID],
    content :: Evidence
  }

-- | The files that have types, with those. Labels and system nodes have none
-- that count.
typedFiles :: (LabelledReading r) => TypeTree -> Eff r [(NID, [NID])]
typedFiles tree = do
  member' <- mapSet labelRef <$> findLabels memberLabel
  members <- for (toList (allTypes tree)) \t ->
    map (\e -> (e.node, [t])) <$> edgesOn Out t (Just member')
  filterM (fmap not . isUntyped . fst) $
    Map.toAscList (map ordNub (Map.fromListWith (flip (<>)) (concat members)))

misfitTypes :: TypeTree -> NID -> [NID] -> Evidence -> Maybe MisfitTypes
misfitTypes tree node stored content = do
  wrong@(_ : _) <- pure (filter (contradicts tree content) stored)
  pure MisfitTypes {..}

-- | The commands that correct the types, each with what it does. A type is only
-- added if no other one fits.
corrections :: TypeTree -> MisfitTypes -> [(Text, Text)]
corrections tree m =
  [ ("to give it the new type", "tag " <> either pathOfType tshow found <> " " <> tshow m.node)
  | all (`elem` m.wrong) m.stored
  ]
    <> [ ("to remove the type " <> describeType tree t, "rm " <> tshow t <> "/./" <> tshow m.node)
       | t <- m.wrong
       ]
  where
    found = fst (findType tree m.content)
    pathOfType mime =
      intercalate "/" $
        -- of several nodes for the top-level type, one must be named, unless tag
        -- makes the type itself, since the table has it
        case toList (fold (lookup mime.type' tree.tops)) of
          top : _ : _ | isNothing (knownType mime) -> [tshow top, renderLabel mime.subtype]
          _ -> [tshow mimeTypesNID, renderLabel mime.type', renderLabel mime.subtype]

describeFoundFor :: TypeTree -> MisfitTypes -> Text
describeFoundFor tree m = either tshow (describeType tree) (fst (findType tree m.content))

describeUncorrected :: TypeTree -> MisfitTypes -> Text
describeUncorrected tree m =
  intercalate "\n" $
    ( "the data of "
        <> tshow m.node
        <> " is now "
        <> describeFoundFor tree m
        <> ", but its type is "
        <> intercalate " and " (map (describeType tree) m.wrong)
        <> " (type-changed)"
    )
      : [why <> ": " <> command | (why, command) <- corrections tree m]

-- | For @check-types@: the node with its types and the one found, and then the
-- commands
describeMisfit :: TypeTree -> MisfitTypes -> [Text]
describeMisfit tree m =
  ( tshow m.node
      <> " has the type "
      <> intercalate " and " (map (describeType tree) m.stored)
      <> ", but its data is "
      <> describeFoundFor tree m
  )
    : ["  " <> command | (_, command) <- corrections tree m]

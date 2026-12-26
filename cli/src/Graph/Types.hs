-- | Reading and writing the types of nodes, which are edges like any others
-- ("Graph.TypeTree", docs/storage-sync-next/imports-types-and-migration.md,
-- "Media types and file extensions")
module Graph.Types
  ( typeTree,
    withTypeTree,
    isInTypeTrees,
    typesOf,
    groupsOf,
    edgesOn,
    isUntyped,
    writeType,
    nodeOfType,
    holdsTextOfLabel,
    namesOf,
    newChild,
  )
where

import Effectful.State.Dynamic (State, evalStateLocal, get, put)
import Error.UserError
import Error.Warn
import Graph.FreshNID
import Graph.GraphEditing (HasGraph)
import Graph.GraphMetadataEditing
import Graph.Labels
import Graph.SystemNodes
import Graph.SystemNodes.Shared (fixedNodes, kindOfNID, nameLabelNID)
import Graph.TypeTree
import Models.Augmentation.Fetcher (fetchAll)
import Models.Connect
import Models.ContentType (Evidence)
import Models.Edge
import Models.FileDates
import Models.Label
import Models.MimeType
import Models.NID
import Models.Node
import Models.Path (memberLabel)
import MyPrelude

-- | The types that the graph has. On node files, which have none that count, it
-- is empty.
typeTree :: (LabelledReading r) => Eff r TypeTree
typeTree =
  labelsAreNodes >>= \case
    False -> pure emptyTree
    True -> do
      tops <- edgesOut mimeTypesNID
      types <- concat <$> traverse edgesOut (ordNub (map (.sink) tops))
      extensions <- edgesOut fileExtensionsNID
      kinds <- map ($> KindOf) . toList <$> getLabelUses kindOfNID
      pure (treeOf (tops <> types <> extensions <> kinds))
  where
    edgesOut n = map (\(text, t) -> Edge n (Named text) t) <$> namedEdges Out n

-- | Whether the node is a type, one for a top-level type, or a root of theirs
isInTypeTrees :: (LabelledReading r) => NID -> Eff r Bool
isInTypeTrees n = do
  tops <- map (.node) <$> edgesOn Out mimeTypesNID Nothing
  let roots = [mimeTypesNID, fileExtensionsNID] <> tops
  if n `elem` roots
    then pure True
    else any ((`elem` roots) . (.node)) <$> edgesOn In n Nothing

-- | Run what gives types to several nodes, which reads the graph's types once
withTypeTree :: (LabelledReading r) => Eff (State TypeTree : r) a -> Eff r a
withTypeTree action = typeTree >>= \tree -> evalStateLocal tree action

-- | The node's types, by id
typesOf :: (LabelledReading r) => TypeTree -> NID -> Eff r [NID]
typesOf tree n = filter (isType tree) <$> groupsOf n

-- | The nodes that this one is a member of
groupsOf :: (LabelledReading r) => NID -> Eff r [NID]
groupsOf n = do
  member' <- findLabels memberLabel
  map (.node) <$> edgesOn In n (Just (mapSet labelRef member'))

edgesOn ::
  (GraphMetadataReading :> r) =>
  Direction -> NID -> Maybe (Set LabelRef) -> Eff r [Connect LabelRef]
edgesOn direction n wanted =
  maybe [] (toList . edges) <$> getNodeEdges n direction wanted
  where
    edges = case direction of
      In -> (.incoming)
      Out -> (.outgoing)

-- | The texts of the plain labels of the edges into the node, which may be names
-- of the file that it is from
namesOf :: (LabelledReading r) => NID -> Eff r [Text]
namesOf = fmap (map fst) . namedEdges In

-- | The texts of the plain labels of the node's edges, and where those lead
namedEdges :: (LabelledReading r) => Direction -> NID -> Eff r [(Text, NID)]
namedEdges direction n = do
  edges <- edgesOn direction n Nothing
  known <- fetchAll fetchLabelInfo (setFromList (map (.transition.nid) edges))
  pure
    [ (text, e.node)
    | e <- edges,
      Just info <- [lookup e.transition.nid known],
      let l = Label e.transition.nid info,
      isPlain l,
      Just text <- [shownText l]
    ]

-- | Give the node the type of its data, unless it has one, is a label or holds
-- the name of one, or is a system node: for whoever gives a node its first data.
-- On node files, nothing writes types.
writeType ::
  (Members [FreshNID, Labels, State TypeTree, Warn UserError] r, HasGraph LabelRef r) =>
  NID ->
  Evidence ->
  Eff r ()
writeType n evidence = whenM (labelsAreNodes <&&> (not <$> isUntyped n)) do
  tree <- get
  whenM (null <$> typesOf tree n) do
    let (found, note) = findType tree evidence
    traverse_ warnText note
    t <- either nodeOfType pure found
    insertEdge (Edge t (labelRef memberLabelNID) n)

-- | Whether the data of the node has no type of its own: that of a system node,
-- or the text of a label
isUntyped :: (LabelledReading r) => NID -> Eff r Bool
isUntyped n
  | n `member` fixedNodes = pure True
  | otherwise = holdsTextOfLabel n

-- | The node of the type, which is made if there is none
nodeOfType ::
  (Members [FreshNID, Labels, State TypeTree] r, HasGraph LabelRef r) => MimeType -> Eff r NID
nodeOfType mime = do
  (tree, t) <- get >>= \tree -> ensureType freshNID write tree mime
  put tree $> t
  where
    write e = do
      label <- case e.transition of
        Named text -> plainLabelFor text
        KindOf -> pure (labelRef kindOfNID)
      insertEdge (e $> label)

-- | Whether the node is a plain label, or holds the name of a label. Its data
-- counts as @text/noeol@, text without a newline at its end
holdsTextOfLabel :: (LabelledReading r) => NID -> Eff r Bool
holdsTextOfLabel n = do
  isLabel <- maybe False (isPlain . Label n) . lookup n <$> getLabelInfos (singletonSet n)
  names <- edgesOn In n (Just (singletonSet (labelRef nameLabelNID)))
  pure (isLabel || not (null names))

-- | A new node with an edge from this one, in a graph whose labels are nodes
newChild ::
  (Members [FreshNID, Labels] effs, HasGraph LabelRef effs) =>
  NID ->
  Text ->
  -- | of what it is imported from
  FileDates ->
  Eff effs NID
newChild parent text dates = do
  n <- freshNID
  unless (dates == noFileDates) $ addImportedNode n dates
  label <- plainLabelFor text
  insertEdge (Edge parent label n)
  pure n

-- | The media types and extensions of nodes, which are edges like any others
-- (docs/storage-sync-next/imports-types-and-migration.md, "Media types and file
-- extensions"):
--
-- > @mime-types -image-> K -png-> T -.-> file
-- > @file-extensions -png-> E -.-> file
module Graph.Types
  ( StoredType (..),
    typesOf,
    extensionsOf,
    writeType,
    holdsTextOfLabel,
    namesOf,
    newChild,
    spec_types,
  )
where

import Effectful.State.Dynamic (State, evalStateLocal)
import Error.UserError
import Graph.FreshNID
import Graph.GraphEditing (HasGraph)
import Graph.GraphMetadataEditing
import Graph.Labels
import Graph.SystemNodes
import Graph.SystemNodes.Shared (fixedNodes, nameLabelNID)
import Graph.TextLabels
import Models.Augmentation.Fetcher (fetchAll)
import Models.Connect
import Models.Edge
import Models.FileDates
import Models.Graph (Graph)
import Models.Label
import Models.MimeType
import Models.NID
import Models.Node
import Models.Path (memberLabel)
import MyPrelude
import Utils.Testing

-- | A type that a node has
data StoredType = StoredType
  { -- | the node of the type, which the node is a member of
    node :: NID,
    name :: MimeType
  }
  deriving stock (Eq, Show)

-- | The node's types in code point order. A type whose text isn't known (its
-- data isn't on this device) is left out.
typesOf :: (LabelledReading r) => NID -> Eff r [StoredType]
typesOf n = do
  types <- groupsOf n
  found <- for types \t -> do
    kinds <- namedFrom t
    for kinds \(subtype, k) -> do
      tops <- filter ((== mimeTypesNID) . snd) <$> namedFrom k
      pure [StoredType t MimeType {type', subtype} | (type', _) <- tops]
  pure . sortOn (\t -> (tshow t.name, t.node)) . ordNubBy (.node) $ concat (concat found)
  where
    ordNubBy f = map snd . mapToList . asMap . mapFromList . map (\x -> ((f x, tshow x.name), x))

-- | The node's extensions in code point order
extensionsOf :: (LabelledReading r) => NID -> Eff r [Text]
extensionsOf n = do
  names <- concat <$> (groupsOf n >>= traverse namedFrom)
  pure . sort . ordNub $ [name | (name, parent) <- names, parent == fileExtensionsNID]

-- | The nodes that this one is a member of
groupsOf :: (LabelledReading r) => NID -> Eff r [NID]
groupsOf n = do
  member' <- findLabels memberLabel
  map (.node) <$> edgesInto n (Just (mapSet labelRef member'))

edgesInto ::
  (GraphMetadataReading :> r) => NID -> Maybe (Set LabelRef) -> Eff r [Connect LabelRef]
edgesInto n wanted = maybe [] (toList . (.incoming)) <$> getNodeEdges n In wanted

-- | The texts of the plain labels of the edges into the node, which may be names
-- of the file that it is from
namesOf :: (LabelledReading r) => NID -> Eff r [Text]
namesOf = fmap (map fst) . namedFrom

-- | 'namesOf', and where the edges come from
namedFrom :: (LabelledReading r) => NID -> Eff r [(Text, NID)]
namedFrom n = do
  edges <- edgesInto n Nothing
  known <- fetchAll fetchLabelInfo (setFromList (map (.transition.nid) edges))
  pure
    [ (text, e.node)
    | e <- edges,
      Just info <- [lookup e.transition.nid known],
      let l = Label e.transition.nid info,
      isPlain l,
      Just text <- [shownText l]
    ]

-- | Give the node the type, unless it has one, is a label or holds the name of
-- one, or is a system node: for whoever gives a node its first data. On node
-- files, nothing writes types.
writeType ::
  (Members [FreshNID, Labels] r, HasGraph LabelRef r) => NID -> MimeType -> Eff r ()
writeType n mime =
  whenM (labelsAreNodes <&&> (not <$> isUntyped) <&&> (null <$> typesOf n)) do
    kinds <- childrenNamed mimeTypesNID mime.type'
    types <- concat <$> traverse (`childrenNamed` mime.subtype) kinds
    t <- case (sort types, kinds) of
      (t : _, _) -> pure t
      ([], k : _) -> newChild k mime.subtype noFileDates
      ([], []) -> do
        k <- newChild mimeTypesNID mime.type' noFileDates
        newChild k mime.subtype noFileDates
    insertEdge (Edge t (labelRef memberLabelNID) n)
  where
    isUntyped
      | n `member` fixedNodes = pure True
      | otherwise = holdsTextOfLabel n

-- | Whether the node is a plain label, or holds the name of a label. Its data
-- counts as @text/noeol@, text without a newline at its end
holdsTextOfLabel :: (LabelledReading r) => NID -> Eff r Bool
holdsTextOfLabel n = do
  isLabel <- maybe False (isPlain . Label n) . lookup n <$> getLabelInfos (singletonSet n)
  names <- edgesInto n (Just (singletonSet (labelRef nameLabelNID)))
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

spec_types :: Spec
spec_types = do
  it "reads every type and extension of a node" do
    reading (typesOf (n 1))
      `shouldBe` Right
        [ StoredType (n 3) (MimeType "image" "png"),
          StoredType (n 4) (MimeType "text" "x")
        ]
    reading (extensionsOf (n 1)) `shouldBe` Right ["jpg", "png"]
  it "reads none of a node without them, or of another shape" do
    reading ((,) <$> typesOf (n 2) <*> extensionsOf (n 2)) `shouldBe` Right ([], [])
    reading (typesOf (n 9)) `shouldBe` Right []
  where
    n = smallNID
    reading ::
      Eff [GraphMetadataEditing, Labels, GraphMetadataEditing' Text, Error UserError, State (Graph Text ())] a ->
      Either String a
    reading =
      first show
        . runPureEff
        . evalStateLocal graph
        . runErrorNoCallStack
        . runInMemoryGraphMetadataEditing
        . textLabels
    graph =
      graphWithEdges
        [ Edge mimeTypesNID "image" (n 2),
          Edge (n 2) "png" (n 3),
          Edge (n 3) "" (n 1),
          Edge mimeTypesNID "text" (n 5),
          Edge (n 5) "x" (n 4),
          Edge (n 4) "" (n 1),
          -- a member of a node directly under the types has none
          Edge (n 5) "" (n 9),
          Edge fileExtensionsNID "png" (n 6),
          Edge (n 6) "" (n 1),
          Edge fileExtensionsNID "jpg" (n 7),
          Edge (n 7) "" (n 1)
        ]

-- | Labels that are nodes, on a store whose labels are texts: node files.
--
-- The label for a text is an id that stands for it ('textNID'): it is a plain
-- label that has the text, no node of the graph has its id, and it is there
-- for every text. Such ids are ordered as the texts are, so everything that
-- goes through edges in order does so as the store does.
module Graph.TextLabels
  ( textLabels,
    textLabelsEx,
    textOfLabel,
    spec_textLabels,
  )
where

import Data.Map.Strict qualified as Map
import Effectful.State.Dynamic (State, evalStateLocal, execStateLocal)
import Error.UserError
import Graph.GraphMetadataEditing
import Graph.Labels
import Graph.SystemNodes.Shared (descriptionLabelNID)
import Graph.Versions (SeenVersions (..))
import Models.Augmentation.Standing
import Models.Connect
import Models.Edge
import Models.Graph (Graph, emptyGraph)
import Models.Label
import Models.NID
import Models.Node
import Models.Path (TypedLabel' (..), memberLabel)
import MyPrelude
import Utils.Testing

textLabels ::
  forall r a.
  (Members [GraphMetadataEditing' Text, Error UserError] r) =>
  Eff (GraphMetadataEditing : Labels : r) a ->
  Eff r a
textLabels = labels . metadata
  where
    labels :: Eff (Labels : r) a -> Eff r a
    labels = interpret \_ -> \case
      GetLabelInfos ns ->
        pure (Map.mapMaybe id (Map.fromSet (fmap info . textOfNID) ns))
      LabelsBeginning text nid ->
        getNodeMetadata @Text nid <&> foldMap \n ->
          setFromList
            [ textLabelRef c.transition
            | c <- toList (n.incoming <> n.outgoing),
              text `isPrefixOf` c.transition
            ]
      FindLabels typed -> case (textOfTyped typed, typed) of
        (Just t, _) -> pure (singletonSet (textNID t))
        (_, ById _ n) -> refuseNode n
        (_, ByText _) -> error "a typed text has a text"
      -- the texts are the labels
      TextsNotRead _ _ -> pure ()
      PlainLabelFor t -> pure (textLabelRef t)
      CreatedPlainLabels -> pure 0
      LabelsAreNodes -> pure False
      IsDryRun -> pure False
      GetNodeTimes _ -> pure (NodeTimes Nothing Nothing)
      AddImportedNode _ _ -> error "node files don't keep the times of nodes"
      NodesWithContent _ -> pure mempty
      LabelsOfUnknownText _ -> pure mempty
      GetLabelUses _ -> pure mempty
      GetRedirects _ -> pure []
      GetUnreached -> error "gc is only for graphs whose labels are nodes"
      GetStanding _ -> pure (Standing 0 False)
      GetDataContents _ -> pure []
      GetQuotedContents _ -> pure []
      GetSeenVersions _ -> pure (SeenVersions [])
      ReadContent _ _ -> noVersions
      ContentsHere _ -> pure mempty
      CopyContent {} -> noVersions
      WriteDataOver {} -> noVersions
      PlanMerge _ -> noStubs
      MergeAsPlanned _ -> noStubs
    noVersions = error "node files have no versions of data"
    noStubs = error "only nodes of a graph whose labels are nodes become stubs"
    info t = (textLabel t).augmentation
    metadata :: Eff (GraphMetadataEditing : Labels : r) a -> Eff (Labels : r) a
    metadata = interpret \_ -> \case
      GetNodeMetadata nid -> fmap known <$> getNodeMetadata nid
      GetNodeEdges nid direction wanted -> do
        texts <- traverse (traverse textOfLabel . setToList) wanted
        fmap known <$> getNodeEdges nid direction (setFromList <$> texts)
      TouchNode nid -> touchNode @Text nid
      DeleteNode nid -> deleteNode @Text nid
      InsertEdge e -> traverse textOfLabel e >>= insertEdge
      DeleteEdge e -> traverse textOfLabel e >>= deleteEdge
      ListNodes -> listNodes @Text
    known :: Node Text () -> Node LabelRef ()
    known = mapLabels textLabelRef

-- | 'textLabels' for tests, where a label that is no text is a bug
textLabelsEx ::
  (GraphMetadataEditing' Text :> r) =>
  Eff (GraphMetadataEditing : Labels : r) a ->
  Eff r a
textLabelsEx =
  fmap (either (error . show) id)
    . runErrorNoCallStack @UserError
    . textLabels
    . inject

-- | The text of a label of such a store. Any other label is a node, which it
-- can't have on an edge.
textOfLabel :: (Error UserError :> r) => LabelRef -> Eff r Text
textOfLabel l = textOfNID l.nid `onNothing` refuseNode l.nid

refuseNode :: (Error UserError :> r) => NID -> Eff r a
refuseNode n =
  throwError . OtherError $
    "this graph's labels are texts, so the node "
      <> tshow n
      <> " can't be the label of an edge in it"
      <> " (no-semantic-labels-in-node-files)"

spec_textLabels :: Spec
spec_textLabels = do
  let running ::
        Eff [GraphMetadataEditing, Labels, GraphMetadataEditing' Text, State (Graph Text ()), Error UserError] a ->
        Either UserError (Graph Text ())
      running =
        runPureEff
          . runErrorNoCallStack
          . execStateLocal (emptyGraph @Text @())
          . runInMemoryGraphMetadataEditing @Text
          . textLabels
      n = smallNID
  it "keeps the text of a label" $
    first show (running (plainLabelFor "a b" >>= \l -> insertEdge (Edge (n 1) l (n 2))))
      `shouldBe` Right (graphWithEdges [edge' 1 "a b" 2])
  it "refuses a node as a label" $
    first show (running (insertEdge (Edge (n 1) (labelRef (n 3)) (n 2))))
      `shouldSatisfy` \case
        Left e -> "no-semantic-labels-in-node-files" `isInfixOf` e
        Right _ -> False
  it "has a text for . and the other system labels" do
    let found typed =
          first show
            . runPureEff
            . runErrorNoCallStack @UserError
            . evalStateLocal (emptyGraph :: Graph Text ())
            . runInMemoryGraphMetadataEditing @Text
            . textLabels
            $ findLabels typed
    found memberLabel `shouldBe` Right (singletonSet (textNID ""))
    found (ById Nothing descriptionLabelNID)
      `shouldBe` Right (singletonSet (textNID "description"))
    found (ById (Just "a") (n 3)) `shouldSatisfy` isLeft
  it "orders labels as their texts" $
    sort (map textNID ["b", "", "a b", "a", "\233"])
      `shouldBe` map textNID ["", "a", "a b", "b", "\233"]

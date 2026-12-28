{-# LANGUAGE TemplateHaskell #-}

-- | The effect of finding out about the labels of a graph, which are nodes
-- (docs/storage-sync-next/labels-and-system-nodes.md), and about what only a
-- graph whose labels are nodes keeps: the times of its nodes, and which nodes
-- have some content. What stores the graph interprets it, with the effects of
-- editing the graph.
module Graph.Labels where

import Graph.GraphMetadataEditing
import Graph.Versions (ContentHere, DataContent, SeenVersions)
import Models.Augmentation.Fetcher
import Models.Augmentation.Standing
import Models.Connect
import Models.Edge
import Models.FileDates
import Models.Label
import Models.NID
import Models.Node
import Models.Path (TypedLabel, TypedLabel' (..))
import MyPrelude

data Labels :: Effect where
  -- | What is known of each of the labels
  GetLabelInfos :: Set NID -> Labels m (Map NID LabelInfo)
  -- | The labels that something typed finds. A text finds the plain labels that
  -- have it, and those that the index has under it. An id finds that label if
  -- it exists; it is refused if the label doesn't have the text typed with it.
  FindLabels :: TypedLabel -> Labels m (Set NID)
  -- | These labels have texts that weren't read and that were needed. If the
  -- command waits for them, the transaction ends here, and runs again once they
  -- are on this device, or fails if nothing can bring one. Otherwise, and if all
  -- are too long to be read, the user is told how many labels were skipped, and
  -- why.
  TextsNotRead :: Bool -> Set KnownLabel -> Labels m ()
  -- | The plain label for a new edge, which is created if there is none: to
  -- be asked for only when the edge is certain to be written
  PlainLabelFor :: Text -> Labels m LabelRef
  -- | How many plain labels the transaction has created
  CreatedPlainLabels :: Labels m Int
  -- | Whether the graph's labels are nodes, and not texts ("Graph.TextLabels").
  -- Such a graph has no tree of dates and no index of file hashes: it keeps
  -- the times and the hashes itself, for 'GetNodeTimes' and
  -- 'NodesWithContent', which know nothing in other graphs.
  LabelsAreNodes :: Labels m Bool
  GetNodeTimes :: NID -> Labels m NodeTimes
  -- | Add a new node, with the dates of the file or folder that it is imported
  -- from. Only of a graph whose labels are nodes.
  AddImportedNode :: NID -> FileDates -> Labels m ()
  -- | The nodes that have the data with this SHA-256 hash
  NodesWithContent :: ByteString -> Labels m (Set NID)
  -- | The edges that the node labels
  GetLabelUses :: NID -> Labels m (Set (Edge LabelRef))
  -- | The nodes that this one was merged into ("Graph.Stubs"): none unless it
  -- is a stub
  GetRedirects :: NID -> Labels m [NID]
  -- | The nodes that the origin doesn't lead to, by id
  GetUnreached :: Labels m [Unreached]
  -- | What a listing says of the node. Nothing of one of another graph.
  GetStanding :: NID -> Labels m Standing
  -- | The different contents of the node's data, the earliest first: several if
  -- it is in conflict. None in other graphs, which don't have versions of data.
  GetDataContents :: NID -> Labels m [DataContent]
  -- | The writes that the node's data is from
  GetSeenVersions :: NID -> Labels m SeenVersions
  -- | One of the contents of the node's data, which its hash names (none is the
  -- deletion)
  ReadContent :: NID -> Maybe ByteString -> Labels m (Maybe ByteString)
  -- | The bytes of each of the contents of the node's data that isn't a
  -- deletion, by its hash, if they are on this device: this asks for no
  -- download. Nothing in other graphs.
  ContentsHere :: NID -> Labels m (Map ByteString ContentHere)
  -- | Make one of the contents of the first node the data of the second, which
  -- settles a conflict there
  CopyContent :: NID -> Maybe ByteString -> NID -> Labels m ()
  -- | Set or delete the node's data, replacing only what these writes wrote
  WriteDataOver :: NID -> SeenVersions -> Maybe ByteString -> Labels m ()
  -- | What merging nodes would do, or why they can't be merged. Only of a graph
  -- whose labels are nodes, as is 'MergeAsPlanned'.
  PlanMerge :: Merging -> Labels m MergePlan
  MergeAsPlanned :: MergePlan -> Labels m ()

-- | A node that the origin doesn't lead to
data Unreached = Unreached
  { node :: NID,
    ledToBy :: LedToBy,
    -- | whether it was deleted or merged, but is still in use
    isDeleted :: Bool
  }
  deriving stock (Eq, Show, Generic)

data LedToBy
  = NoSystemNode
  | -- | but not a tag
    AnotherSystemNode
  | -- | and maybe another system node
    ATag
  deriving stock (Eq, Ord, Show, Generic)

-- | When a node was created and last changed, as far as that is known
data NodeTimes = NodeTimes {created :: Maybe UTCTime, modified :: Maybe UTCTime}
  deriving stock (Eq, Show, Generic)

-- | Nodes to merge: at least two
data Merging = Merging
  { nodes :: Set NID,
    -- | the node whose data the survivor gets, if the user named one
    kept :: Maybe NID,
    -- | how messages name a node
    describe :: NID -> Text,
    -- | the command that keeps the data of the node
    keeping :: NID -> Text
  }

data MergePlan = MergePlan
  { survivor :: NID,
    -- | the nodes that become stubs
    merged :: Set NID,
    -- | whose data the survivor gets, if it is not to stay as it is
    dataFrom :: Maybe NID,
    -- | the nodes whose data is lost
    discarded :: [NID],
    -- | the redirects to nodes that aren't part of the merge, which are given
    -- up, by the nodes that have them
    dropped :: [(NID, NID)],
    -- | how many edges move to the survivor
    copies :: Int
  }
  deriving stock (Eq, Show, Generic)

makeEffect ''Labels

fetchLabelInfo :: (Labels :> r) => Fetcher (Eff r) LabelInfo
fetchLabelInfo = fetcher (OtherLabel mempty mempty mempty) getLabelInfos

-- | The node with what is known of its labels
knowingLabels ::
  (Labels :> r) => Maybe (Node LabelRef a) -> Eff r (Maybe (Node KnownLabel a))
knowingLabels = traverse (labelsWith fetchLabelInfo)

-- | 'FindLabels', with what is known of each
labelsNamed :: (Labels :> r) => TypedLabel -> Eff r (Set KnownLabel)
labelsNamed typed = do
  found <- findLabels typed
  setFromList . map (uncurry Label) . mapToList
    <$> fetchAll fetchLabelInfo found

-- | The nodes that an edge with the text leads to from this one, by id. In a
-- graph whose labels are nodes, any plain label with the text counts.
childrenNamed ::
  (GraphMetadataReading :> r, Labels :> r) => NID -> Text -> Eff r [NID]
childrenNamed parent text = do
  found <- labelsNamed (ByText text)
  let labels = setFromList [labelRef l.nid | l <- toList found, isPlain l]
  there <- getNodeEdges parent Out (Just labels)
  pure . sort . ordNub $ maybe [] (map (.node) . toList . (.outgoing)) there

-- | What a path is matched against needs both
type LabelledReading r = (GraphMetadataReading :> r, Labels :> r)

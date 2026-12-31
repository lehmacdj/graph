{-# LANGUAGE TemplateHaskell #-}

-- | The effect of finding out about the labels of a graph, which are nodes
-- (docs/storage-sync-next/labels-and-system-nodes.md), and about what only a
-- graph whose labels are nodes keeps: the times of its nodes, and which nodes
-- have some content. What stores the graph interprets it, with the effects of
-- editing the graph.
module Graph.Labels where

import Error.UserError
import Graph.GraphMetadataEditing
import Graph.Versions (ContentHere, DataContent, QuotedContent, SeenVersions)
import Models.Augmentation.Fetcher
import Models.Augmentation.Standing
import Models.Connect
import Models.Edge
import Models.FileData
import Models.FileDates
import Models.Label
import Models.NID
import Models.Node
import Models.Path (TypedLabel, TypedLabel' (..))
import MyPrelude

data Labels :: Effect where
  -- | What is known of each of the labels
  GetLabelInfos :: Set NID -> Labels m (Map NID LabelInfo)
  -- | The labels of the node's edges, in both directions, but maybe without
  -- some that have no text which begins with this one: of thousands of labels,
  -- those worth asking 'GetLabelInfos' about, which takes far longer for each
  LabelsBeginning :: Text -> NID -> Labels m (Set LabelRef)
  -- | The labels that something typed finds. A text finds the plain labels that
  -- have it, and those that the index has under it. An id finds that label if
  -- it exists; it is refused if the label doesn't have the text typed with it.
  FindLabels :: TypedLabel -> Labels m (Set NID)
  -- | These labels have texts that weren't read and that were needed, by a part
  -- of the path that says this of such labels ('missingTexts'). If it waits, the transaction ends here, and runs again once they
  -- are on this device, or fails if nothing can bring one. Otherwise, and if all
  -- are too long to be read, the user is told how many labels were skipped, and
  -- why.
  TextsNotRead :: Maybe MissingTexts -> Set KnownLabel -> Labels m ()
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
  -- | Whether nothing is written, and what would be is said instead. Not known
  -- of other graphs than SQLite ones.
  IsDryRun :: Labels m Bool
  GetNodeTimes :: NID -> Labels m NodeTimes
  -- | Add a new node, with the dates of the file or folder that it is imported
  -- from. Only of a graph whose labels are nodes.
  AddImportedNode :: NID -> FileDates -> Labels m ()
  -- | The nodes that have the data with this SHA-256 hash
  NodesWithContent :: ByteString -> Labels m (Set NID)
  -- | The labels of the node's edges, in either direction, of which not even a
  -- hash of a text is known, because the operation that creates the label may
  -- not have arrived. None in a graph that isn't synced.
  LabelsOfUnknownText :: NID -> Labels m (Set LabelRef)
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
  -- | The same, to list them for the user: only this reads the data, which can
  -- take long
  GetQuotedContents :: NID -> Labels m [QuotedContent]
  -- | The writes that the node's data is from
  GetSeenVersions :: NID -> Labels m SeenVersions
  -- | One of the contents of the node's data, which its hash names (none is the
  -- deletion), a blob as its file
  ReadContent :: NID -> Maybe ByteString -> Labels m (Maybe (Either ByteString FileData))
  -- | Each of the contents of the node's data that isn't a deletion, by its
  -- hash, if it is on this device, a large one as the graph's file: this asks
  -- for no download. Nothing in other graphs.
  ContentsHere :: NID -> Labels m (Map ByteString (ContentHere (Either ByteString FileData)))
  -- | Make one of the contents of the first node the data of the second, which
  -- settles a conflict there
  CopyContent :: NID -> Maybe ByteString -> NID -> Labels m ()
  -- | Set or delete the node's data, replacing only what these writes wrote. A
  -- file is a blob that was stored before the transaction.
  WriteDataOver :: NID -> SeenVersions -> Maybe (Either ByteString FileData) -> Labels m ()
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

-- | What a path has to lead to. The id of a node can stand for a way to it, but
-- not for the edge that a path ends with.
data OnePlace = OneNode | OneEdge

-- | Resolve a path that has to lead to one node or edge, for a command that
-- changes the graph: refused if a regex skips a label whose text can't be had,
-- since that one could match too, unless the path says to skip it
-- (docs/storage-sync-next/labels-and-system-nodes.md, "Label texts on a
-- device")
needingOne :: (Labels :> r, Error UserError :> r) => OnePlace -> Eff r a -> Eff r a
needingOne place = interpose \env -> \case
  TextsNotRead setting labels
    | isNothing setting || (setting == Just WaitForTexts && not (any canBeWaitedFor labels)) ->
        throwError (OtherError (refusal labels))
  operation -> passthrough env operation
  where
    refusal labels =
      intercalate "\n" $
        ( "this command needs a path that leads to one place, but a regex in it"
            <> " can't test "
            <> counted (length labels)
            <> " whose text can't be had, and which could match too: "
            <> intercalate ", " (map renderKnownLabel (take 5 (toList labels)))
            <> (if length labels > 5 then ", …" else "")
            <> "; nothing was changed. Write the id of the label (*@N)"
            <> ( case place of
                   OneNode -> " or of the node (@N)"
                   OneEdge -> ""
               )
            <> " instead of the regex, "
            <> ( if all ((== NotOnDevice) . snd) (concatMap unreadTexts labels)
                   then
                     "put %override({label-texts = wait}, …) around the regex to"
                       <> " wait for the texts, "
                   else ""
               )
            <> "or put %override({label-texts = skip}, …) around it to take"
            <> " what matches among the other labels (label-skipped)"
        )
          : toList (faultNote (\n -> "the text of " <> counted n <> " can't be read") labels)
    counted n = tshow n <> if n == 1 then " label" else " labels"

-- | What a path is matched against needs both
type LabelledReading r = (GraphMetadataReading :> r, Labels :> r)

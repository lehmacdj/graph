{-# LANGUAGE TemplateHaskell #-}

-- | The system nodes of SQLite graphs, from @shared/system-nodes.json@, which
-- every implementation uses (docs/storage-sync-next/labels-and-system-nodes.md,
-- "System nodes"). Those of node-file graphs are in "Graph.SystemNodes".
module Graph.SystemNodes.Shared
  ( SystemNode (..),
    systemNodes,
    hierarchyLabels,
    systemNodeNamed,
    fixedNodes,
    nodesWithFixedData,
    labelsNID,
    plainLabelsNID,
    nameLabelNID,
    descriptionLabelNID,
    mergedIntoNID,
    spec_sharedSystemNodes,
  )
where

import Data.Aeson
import Graph.SystemNodes (memberLabelNID)
import Language.Haskell.TH.Syntax (addDependentFile, runIO)
import Language.Haskell.TH.Syntax qualified as TH
import Models.NID
import MyPrelude
import Utils.Testing.External

data SystemNode = SystemNode
  { nid :: NID,
    name :: Text,
    -- | the name of the node that links to it in the hierarchy. The root has
    -- none.
    parent :: Maybe Text,
    -- | whether it is a label that programs write
    isLabel :: Bool,
    -- | whether it has an entry in the label index
    isIndexed :: Bool,
    -- | the node that describes it, and its text
    description :: Maybe (NID, Text),
    isForNodeFilesOnly :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON SystemNode where
  parseJSON = withObject "SystemNode" \o -> do
    nid <- o .: "id"
    name <- o .: "name"
    parent <- o .:? "parent"
    isLabel <- o .:? "systemLabel" .!= False
    isIndexed <- o .:? "indexed" .!= False
    description <-
      o .:? "description" >>= traverse \d -> (,) <$> d .: "id" <*> d .: "text"
    isForNodeFilesOnly <- o .:? "nodeFilesOnly" .!= False
    pure SystemNode {..}

data PlainLabel = PlainLabel {nid :: NID, text :: Text}

instance FromJSON PlainLabel where
  parseJSON = withObject "PlainLabel" \o -> PlainLabel <$> o .: "id" <*> o .: "text"

data Definitions = Definitions
  { nodes :: [SystemNode],
    plainLabels :: [PlainLabel]
  }
  deriving stock (Generic)
  deriving anyclass (FromJSON)

definitions :: Definitions
definitions =
  either (error . ("shared/system-nodes.json: " <>)) id . eitherDecodeStrict $
    encodeUtf8 contents
  where
    contents :: Text
    contents =
      $( do
           let path = "../shared/system-nodes.json"
           addDependentFile path
           text <- runIO (readFileUtf8 path)
           TH.lift text
       )

-- | The system nodes that a SQLite graph has
systemNodes :: [SystemNode]
systemNodes = filter (not . (.isForNodeFilesOnly)) definitions.nodes

-- | The plain labels with fixed ids, which spell the names of the hierarchy
hierarchyLabels :: Map Text NID
hierarchyLabels = mapFromList [(l.text, l.nid) | l <- definitions.plainLabels]

-- | Every node of a SQLite graph that has a fixed id
fixedNodes :: Set NID
fixedNodes =
  setFromList (map (.nid) systemNodes <> [n | Just (n, _) <- map (.description) systemNodes])
    <> setFromList (toList hierarchyLabels)

-- | Those whose data can't be changed: all but the plain labels of the
-- hierarchy, whose texts only decide what the user types and sees
nodesWithFixedData :: Set NID
nodesWithFixedData = fixedNodes `difference` setFromList (toList hierarchyLabels)

-- | The system node with this name, which the shared file must define
systemNodeNamed :: Text -> NID
systemNodeNamed name =
  maybe (error ("no system node " <> show name)) (.nid) $
    find ((== name) . (.name)) systemNodes

-- | The label index
labelsNID :: NID
labelsNID = systemNodeNamed "labels"

-- | The node with the membership edges of the plain labels
plainLabelsNID :: NID
plainLabelsNID = systemNodeNamed "plain-labels"

nameLabelNID, descriptionLabelNID, mergedIntoNID :: NID
nameLabelNID = systemNodeNamed "name"
descriptionLabelNID = systemNodeNamed "description"

-- | The label of the edge from a merged node to what it was merged into
mergedIntoNID = systemNodeNamed "merged-into"

spec_sharedSystemNodes :: Spec
spec_sharedSystemNodes = do
  it "has the member label that paths write as ." $
    systemNodeNamed "." `shouldBe` memberLabelNID
  it "has a plain label for every name in the hierarchy" $
    keysSet hierarchyLabels
      `shouldBe` setFromList [n.name | n <- systemNodes, isJust n.parent]
  it "has a parent for every node but the root" $
    [n.name | n <- systemNodes, maybe True (`notElem` map (.name) systemNodes) n.parent]
      `shouldBe` ["system-nodes"]
  it "has the system labels, and only them, in system-edges" $
    [n.name | n <- systemNodes, n.parent == Just "system-edges"]
      `shouldBe` [n.name | n <- systemNodes, n.isLabel]
  it "has every id once" do
    let ids =
          map (.nid) systemNodes
            <> toList hierarchyLabels
            <> [n | Just (n, _) <- map (.description) systemNodes]
    length (asSet (setFromList ids)) `shouldBe` length ids

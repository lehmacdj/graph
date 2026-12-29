-- | The augmentations that read the system nodes through paths.
module Models.Augmentation.FetchSpec where

import Effectful.State.Dynamic
import Error.UserError
import Graph.Augmentation
import Graph.GraphMetadataEditing
import Graph.Labels (Labels (..))
import Graph.SystemNodes
import Graph.TextLabels
import Models.Augmentation.Fetcher
import Models.Augmentation.FileType
import Models.Augmentation.Tags
import Models.Edge
import Models.FileTypeInfo
import Models.Graph (Graph)
import Models.Label
import Models.MimeType
import Models.NID
import Models.Node
import MyPrelude
import Utils.Testing

file :: NID
file = smallNID 1

-- | A file tagged foo and bar, with extension png and mime type image/png.
fixture :: Graph Text ()
fixture =
  graphWithEdges
    [ Edge tagsNID "foo" (smallNID 2),
      Edge (smallNID 2) "" file,
      Edge tagsNID "bar" (smallNID 3),
      Edge (smallNID 3) "" file,
      Edge fileExtensionsNID "png" (smallNID 4),
      Edge (smallNID 4) "" file,
      Edge mimeTypesNID "image" (smallNID 5),
      Edge (smallNID 5) "png" (smallNID 6),
      Edge (smallNID 6) "" file
    ]

runFetch ::
  Graph Text () ->
  Eff '[GraphMetadataEditing, Labels, GraphMetadataEditing' Text, Error UserError, State (Graph Text ())] a ->
  Either String a
runFetch g action =
  first show $
    action
      & textLabels
      & runInMemoryGraphMetadataEditing
      & runErrorNoCallStack
      & evalStateLocal g
      & runPureEff

data Reading
  = WholeNode NID
  | EdgesOf NID Direction (Maybe (Set LabelRef))
  | TextOf NID
  deriving stock (Eq, Ord, Show)

-- | List nodes with their tags, in a graph whose labels are nodes (though
-- texts stand for them here): the tags, and everything that was read for it
listingOf ::
  Set NID -> Graph Text () -> Either String (Map NID (Set Text), [Reading])
listingOf nodes g =
  fmap (bimap (map (.augmentation.tags)) sort)
    . runFetch g
    . runStateLocal []
    . interpose @GraphMetadataEditing
      ( \env op -> do
          case op of
            GetNodeMetadata n -> noting [WholeNode n]
            GetNodeEdges n direction labels -> noting [EdgesOf n direction labels]
            _ -> pure ()
          passthrough env op
      )
    . interpose @Labels
      ( \env -> \case
          LabelsAreNodes -> pure True
          op@(GetLabelInfos ns) -> noting (map TextOf (toList ns)) *> passthrough env op
          op -> passthrough env op
      )
    $ getNodesWith fetchTags nodes
  where
    noting :: (State [Reading] :> r) => [Reading] -> Eff r ()
    noting = modify . (<>)

spec_listingReads :: Spec
spec_listingReads = describe "listing a node" do
  let listed =
        listingOf (singletonSet file) . graphWithEdges $
          [ Edge tagsNID "foo" (smallNID 2),
            Edge (smallNID 2) "" file,
            Edge tagsNID "of another node" (smallNID 3),
            Edge (smallNID 3) "" (smallNID 4),
            Edge file "to" (smallNID 4),
            Edge (smallNID 4) "from" file
          ]
      readings = snd <$> listed
      member' = textNID ""
  it "finds its tags" $
    fst <$> listed `shouldBe` Right (singletonMap file (singletonSet "foo"))
  it "reads the names of only the tags that it has" $
    fmap (\rs -> [l | TextOf l <- rs]) readings
      `shouldBe` Right (sort [member', textNID "foo"])
  it "reads whether it is there, and of its edges only those from tags" $
    fmap (filter (/= EdgesOf tagsNID Out Nothing) . filter (\case TextOf _ -> False; _ -> True)) readings
      `shouldBe` Right
        ( sort
            [ EdgesOf file Out (Just mempty),
              EdgesOf file In (Just (singletonSet (labelRef member')))
            ]
        )
  it "reads the tags once for many nodes, and each of their names once" do
    let nodes = map smallNID [10 .. 29]
        tagged =
          listingOf (setFromList nodes) . graphWithEdges $
            [Edge tagsNID "foo" (smallNID 2), Edge tagsNID "bar" (smallNID 3)]
              <> [Edge (smallNID t) "" n | n <- nodes, t <- [2, 3]]
        times reading = length . filter (== reading) . snd <$> tagged
    fmap fst tagged
      `shouldBe` Right (mapFromList [(n, setFromList ["bar", "foo"]) | n <- nodes])
    times (EdgesOf tagsNID Out Nothing) `shouldBe` Right 1
    for_ ["foo", "bar"] \name -> times (TextOf (textNID name)) `shouldBe` Right 1

spec_fetchAugmentations :: Spec
spec_fetchAugmentations = describe "fetching augmentations" do
  it "reads every tag of a node" $
    fmap (.tags) (runFetch fixture (fetchOne fetchTags file))
      `shouldBe` Right (setFromList ["foo", "bar"])
  it "reads no tags of an untagged node" $
    fmap (.tags) (runFetch fixture (fetchOne fetchTags (smallNID 2)))
      `shouldBe` Right mempty
  it "reads the file extension" $
    fmap (.extension) (runFetch fixture (fetchFileExtension file))
      `shouldBe` Right (Just "png")
  it "reads the file type" $
    fmap (.fileType) (runFetch fixture (fetchFileType file))
      `shouldBe` Right
        ( Just
            FileTypeInfo
              { mimeType = MimeType {type' = "image", subtype = "png"},
                extension = "png"
              }
        )
  it "has no file type without metadata" $
    fmap (.fileType) (runFetch fixture (fetchFileType (smallNID 2)))
      `shouldBe` Right Nothing

-- | The labels of edges. In the design to build a label is a node
-- (docs/storage-sync-next/labels-and-system-nodes.md), and what is known of
-- it is an augmentation, as of any node: it is fetched with the same
-- 'Fetcher's and combined into the same bundles.
module Models.Label
  ( Label (..),
    LabelRef,
    labelRef,
    withoutInfo,
    labelsWith,
    mapLabels,

    -- * What is known of a label
    LabelInfo (..),
    LabelText (..),
    KnownLabel,
    isPlain,
    labelTexts,
    twinKey,
    shownText,
    WhyNotRead (..),
    lacksText,
    hasUnknownText,
    unreadTexts,
    canBeWaitedFor,
    textsToFetch,
    faultNote,
    renderKnownLabel,
    labelAsTyped,
    typedLabel,
    typedIn,
    listingOrder,

    -- * Labels that are texts
    textLabel,
    textOfTyped,
    textLabelRef,
    spec_label,
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Graph.SystemNodes (memberLabelNID)
import Graph.SystemNodes.Shared
import Models.Augmentation.Fetcher
import Models.Connect
import Models.NID
import Models.Node
import Models.Path (TypedLabel, TypedLabel' (..), memberLabel)
import MyPrelude hiding (at, first, hash, keys)
import Utils.Testing

-- | The node that labels an edge, with what this layer knows of it. (Not a
-- 'Node': that has the labels of its own edges, and so on without end.)
--
-- The id is the label: 'Eq', 'Ord' and 'Show' look at nothing else.
data Label a = Label {nid :: NID, augmentation :: a}
  deriving stock (Generic, Functor, Foldable, Traversable)
  deriving anyclass (NFData)

instance Eq (Label a) where
  (==) = (==) `on` (.nid)

instance Ord (Label a) where
  compare = comparing (.nid)

instance Show (Label a) where
  show l = "*" <> show l.nid

-- | A label of which only the id is known
type LabelRef = Label ()

labelRef :: NID -> LabelRef
labelRef n = Label n ()

withoutInfo :: Label a -> LabelRef
withoutInfo = void

-- | Fetch something about each label of the node's edges, in one call
labelsWith ::
  (Functor m) => Fetcher m b -> Node (Label a) x -> m (Node (Label b) x)
labelsWith f n =
  fetchAll f (labelIds n.incoming <> labelIds n.outgoing) <&> \found ->
    let -- a fetcher has a value for every node that it is asked about
        fetched l = Label l.nid (findWithDefault (missing l) l.nid found)
        missing l = error ("nothing was fetched for the label " <> show l)
     in -- the ids are the same, so the order is
        mapLabels fetched n
  where
    labelIds = Set.map \c -> c.transition.nid

-- | Change the labels of the node's edges by a function that keeps their order
mapLabels :: (a -> b) -> Node a x -> Node b x
mapLabels f n =
  Node
    { nid = n.nid,
      incoming = withLabels n.incoming,
      outgoing = withLabels n.outgoing,
      augmentation = n.augmentation
    }
  where
    withLabels = Set.mapMonotonic \c -> Connect (f c.transition) c.node

-- | What a label is and the texts that it has
-- (docs/storage-sync-next/labels-and-system-nodes.md)
data LabelInfo
  = -- | with its texts: several while its data is in conflict
    PlainLabel (Set LabelText)
  | -- | any other node, with its names, which are only for display, and its
    -- keys, by which the index finds it, and the nodes that hold a name
    -- whose data is in conflict
    OtherLabel {names :: Set LabelText, keys :: Set LabelText, disputed :: Set NID}
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

data LabelText
  = LabelText Text
  | -- | the data isn't UTF-8 in NFC, so it counts as no text
    NotText
  | -- | the data, with this hash, wasn't read
    NotRead ByteString WhyNotRead
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

data WhyNotRead
  = -- | it isn't on this device, and the sync service can bring it
    NotOnDevice
  | -- | it is so long that it isn't read to show or test it
    TooLong
  | -- | something is wrong with its file or its bytes in the database: what to
    -- tell the user
    AtFault Text
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

type KnownLabel = Label LabelInfo

isPlain :: KnownLabel -> Bool
isPlain l = case l.augmentation of
  PlainLabel _ -> True
  OtherLabel {} -> False

-- | Every text that a regex tests of the label: the texts of a plain label,
-- and the names and keys of another
labelTexts :: KnownLabel -> [Text]
labelTexts l = case l.augmentation of
  PlainLabel texts -> known texts
  OtherLabel nameTexts keyTexts _ ->
    toList (systemText l) <> known (nameTexts <> keyTexts)

-- | What two labels have in common that count as one label, "twins": plain
-- labels with the same text. Any other label is only itself.
twinKey :: Label LabelInfo -> Either NID (Set LabelText)
twinKey l = case l.augmentation of
  -- texts that aren't known differ, as far as anyone can tell
  PlainLabel texts | not (null texts), NotText `notMember` texts -> Right (Set.map byHash texts)
  _ -> Left l.nid
  where
    byHash = \case
      NotRead hash _ -> NotRead hash NotOnDevice
      text -> text

-- | The text that a label is shown by, if one is known: of a system label the
-- one that this program has for it unless the user has given it another
-- ('systemText'), of a plain label its text, and of any
-- other its first name, or else its first key
shownText :: KnownLabel -> Maybe Text
shownText l = case l.augmentation of
  PlainLabel texts -> headMay (known texts)
  OtherLabel nameTexts keyTexts _ ->
    systemText l <|> headMay (known nameTexts) <|> headMay (known keyTexts)

-- | Whether the label is shown by its id because a text of it can't be had. (Of
-- one that is too long, a listing says nothing.)
lacksText :: KnownLabel -> Bool
lacksText l = isNothing (shownText l) && canBeWaitedFor l

-- | Whether not even the hash of a text of it is known, so that a typed text
-- can't be compared with it
hasUnknownText :: KnownLabel -> Bool
hasUnknownText l =
  isNothing (systemName l) && case l.augmentation of
    PlainLabel texts -> null texts
    OtherLabel nameTexts keyTexts _ -> null (nameTexts <> keyTexts)

-- | The hashes of all of its texts that weren't read, and why
unreadTexts :: KnownLabel -> [(ByteString, WhyNotRead)]
unreadTexts l =
  [ (hash, why)
  | NotRead hash why <- toList case l.augmentation of
      PlainLabel own -> own
      OtherLabel nameTexts keyTexts _ -> nameTexts <> keyTexts
  ]

-- | Whether a text of it would be read if its file were there and right
canBeWaitedFor :: KnownLabel -> Bool
canBeWaitedFor = any ((/= TooLong) . snd) . unreadTexts

-- | The hashes of its texts that the sync service can bring
textsToFetch :: KnownLabel -> [ByteString]
textsToFetch l = [hash | (hash, NotOnDevice) <- unreadTexts l]

-- | What to tell the user of the labels whose texts can't be read, if there are
-- any, given what to say of that many labels: what is wrong with each text, up to
-- ten
faultNote :: (Int -> Text) -> Set KnownLabel -> Maybe Text
faultNote ofLabels labels =
  justIfTrue (not (null faults)) . intercalate "\n" $
    (ofLabels (length faults) <> " (label-text-not-readable):")
      : map ("  " <>) (take 10 (concat faults))
        <> ["  ... and " <> tshow more <> " more" | more > 0]
  where
    faults = filter (not . null) [mapMaybe (fault l . snd) (unreadTexts l) | l <- toList labels]
    fault l = \case
      NotOnDevice -> Nothing
      TooLong -> Just $ "the text of " <> tshow l <> " is too long: over 64 KiB (label-text-too-long)"
      AtFault why -> Just why
    more = length (concat faults) - 10

known :: Set LabelText -> [Text]
known texts = [t | LabelText t <- toList texts]

-- | The text that this program has for a system label. If the label has keys in
-- the index and this isn't one of them, the user has renamed the key, and the
-- label goes by its first key.
systemText :: KnownLabel -> Maybe Text
systemText l = case (systemName l, l.augmentation) of
  (Just name, OtherLabel {keys})
    | texts@(first : _) <- known keys, name `notElem` texts -> Just first
  (name, _) -> name

systemName :: Label a -> Maybe Text
systemName l =
  (.name) <$> find (\s -> s.isLabel && s.nid == l.nid) systemNodes

-- | The label in a message: its text quoted, or its id
renderKnownLabel :: KnownLabel -> Text
renderKnownLabel l = maybe (tshow l) tshow (shownText l)

-- | The text that a path writes the label as, or its id if it has none.
-- (A path can't name a label by its id yet.)
labelAsTyped :: KnownLabel -> Text
labelAsTyped l = fromMaybe (tshow l) (shownText l)

-- | How a path writes exactly this label. (A label of a store whose labels are
-- texts is its text.)
typedLabel :: KnownLabel -> TypedLabel
typedLabel l
  | Just t <- textOfNID l.nid = ByText t
  | l.nid == memberLabelNID = memberLabel
  | otherwise = ById (shownText l) l.nid

-- | How a listing of these labels writes one of them, so that a path which has
-- it typed back means that label also where it creates an edge
typedIn :: [KnownLabel] -> KnownLabel -> TypedLabel
typedIn listed = \l -> case (shownText l, l.augmentation) of
  (Just t, PlainLabel _) | t `notMember` indexTexts -> ByText t
  (Just t, OtherLabel _ keys inConflict)
    | l.nid /= memberLabelNID,
      -- its text may be another once the conflict is settled
      null inConflict,
      LabelText t `member` keys,
      findWithDefault 0 t shownBy == 1 ->
        ByText t
  _ -> typedLabel l
  where
    labels = toList (asSet (setFromList listed))
    indexTexts =
      setFromList [t | l <- labels, OtherLabel _ keys _ <- [l.augmentation], t <- known keys] :: Set Text
    -- how many of the labels each text shows
    shownBy = Map.fromListWith (+) [(t, 1 :: Int) | l <- labels, Just t <- [shownText l]]

-- | Listings are sorted by the texts that labels are shown by, with those that
-- have none last, and then by the ids of the labels
listingOrder :: KnownLabel -> (Bool, Maybe Text, NID)
listingOrder l = (isNothing text, text, l.nid)
  where
    text = shownText l

-- | The text that a typed label means in a store whose labels are texts. It has
-- no node that is a label, but the texts that it has always used for the
-- system labels are their names, and for the member label the empty text.
textOfTyped :: TypedLabel -> Maybe Text
textOfTyped = \case
  ByText t -> Just t
  l | l == memberLabel -> Just ""
  ById _ n -> systemName (labelRef n)

-- | The label with this text, of a store whose labels are texts and not nodes
-- ("Graph.TextLabels")
textLabel :: Text -> KnownLabel
textLabel t =
  Label (textNID t) (PlainLabel (singletonSet (LabelText t)))

textLabelRef :: Text -> LabelRef
textLabelRef = labelRef . textNID

spec_label :: Spec
spec_label = do
  let label = Label (smallNID 1)
  it "is the same label whatever is known of it" do
    label 'a' `shouldBe` label 'b'
    compare (label 'b') (Label (smallNID 2) 'a') `shouldBe` LT
  it "is fetched once for all the edges that have it" do
    asked <- newIORef []
    let n =
          Node
            { nid = smallNID 9,
              incoming = setFromList [Connect (labelRef (smallNID 2)) (smallNID 3)],
              outgoing =
                setFromList
                  [Connect (labelRef (smallNID l)) (smallNID 4) | l <- [1, 2]],
              augmentation = ()
            }
        fetch = fetcher "" \ns ->
          modifyIORef' asked (ns :) $> mapFromList [(smallNID 2, "two" :: Text)]
    labelled <- labelsWith fetch n
    readIORef asked `shouldReturn` [setFromList [smallNID 1, smallNID 2]]
    map (.transition.augmentation) (toList labelled.outgoing) `shouldBe` ["", "two"]
    map (.transition.augmentation) (toList labelled.incoming) `shouldBe` ["two"]

  it "is written in a listing as typing it back needs" do
    let text = singletonSet . LabelText
        plain i t = Label (smallNID i) (PlainLabel (text t))
        other i name keys = Label (smallNID i) (OtherLabel name keys mempty)
        as `areWritten` bs = map (tshow . typedIn as) as `shouldBe` bs
        at i = tshow (smallNID i)
    [plain 1 "a", other 2 (text "b") (text "b"), Label memberLabelNID (OtherLabel mempty mempty mempty)]
      `areWritten` ["\"a\"", "\"b\"", "."]
    -- the plain label's text would mean the indexed label
    [plain 1 "a", other 2 (text "a") (text "a")]
      `areWritten` ["\"a\"" <> at 1, "\"a\"" <> at 2]
    [plain 1 "a", other 2 (text "b") (text "a")]
      `areWritten` ["\"a\"" <> at 1, "\"b\"" <> at 2]
    -- a name doesn't find a label
    [plain 1 "a", other 2 (text "a") mempty]
      `areWritten` ["\"a\"", "\"a\"" <> at 2]
    -- twins are written alike
    [plain 1 "a", plain 2 "a", plain 3 "."] `areWritten` ["\"a\"", "\"a\"", "\".\""]
    [other 1 mempty mempty, Label (smallNID 2) (PlainLabel (singletonSet NotText))]
      `areWritten` ["*" <> at 1, "*" <> at 2]
  it "counts as one with a twin whose text can't be had for another reason" do
    let lacking i hash why = Label (smallNID i) (PlainLabel (singletonSet (NotRead hash why)))
    twinKey (lacking 1 "hash" NotOnDevice) `shouldBe` twinKey (lacking 2 "hash" (AtFault "damaged"))
    twinKey (lacking 1 "hash" NotOnDevice) `shouldNotBe` twinKey (lacking 2 "other" NotOnDevice)
  it "says what is wrong with up to ten texts" do
    let l i = Label (smallNID i) (PlainLabel (singletonSet (NotRead (tshowBytes i) (AtFault ("why " <> tshow i)))))
        tshowBytes = encodeUtf8 . tshow
        long = Label (smallNID 1) (PlainLabel (singletonSet (NotRead "hash" TooLong)))
        note ls = lines <$> faultNote ((<> " labels") . tshow) (setFromList ls)
    note [] `shouldBe` Nothing
    note [Label (smallNID 1) (PlainLabel (singletonSet (NotRead "hash" NotOnDevice)))] `shouldBe` Nothing
    note [long]
      `shouldBe` Just
        [ "1 labels (label-text-not-readable):",
          "  the text of " <> tshow long <> " is too long: over 64 KiB (label-text-too-long)"
        ]
    note [l 1, l 2] `shouldBe` Just ["2 labels (label-text-not-readable):", "  why 1", "  why 2"]
    (drop 11 <$> note (map l [1 .. 12])) `shouldBe` Just ["  ... and 2 more"]
  it "is sorted by the text it is shown by, and last without one" do
    let l i t = Label (smallNID i) (PlainLabel (maybe mempty (singletonSet . LabelText) t))
    map (.nid) (sortOn listingOrder [l 1 Nothing, l 2 (Just "b"), l 4 (Just "a"), l 3 (Just "b")])
      `shouldBe` map smallNID [4, 2, 3, 1]

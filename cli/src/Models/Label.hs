-- | The labels of edges. In the design to build a label is a node
-- (docs/storage-sync-next/labels-and-system-nodes.md), and what is known of
-- it is an augmentation, as of any node: it is fetched with the same
-- 'Fetcher's and combined into the same bundles.
module Models.Label
  ( Label (..),
    LabelRef,
    labelRef,
    labelsWith,
    spec_label,
  )
where

import Data.Set qualified as Set
import Models.Augmentation.Fetcher
import Models.Connect
import Models.NID
import Models.Node
import MyPrelude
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

-- | Fetch something about each label of the node's edges, in one call
labelsWith ::
  (Functor m) => Fetcher m b -> Node (Label a) x -> m (Node (Label b) x)
labelsWith f n =
  fetchAll f (labelIds n.incoming <> labelIds n.outgoing) <&> \found ->
    let -- a fetcher has a value for every node that it is asked about
        known l = Label l.nid (findWithDefault (missing l) l.nid found)
        missing l = error ("nothing was fetched for the label " <> show l)
        -- the ids are the same, so the order is
        withLabels =
          Set.mapMonotonic \c -> Connect (known c.transition) c.node
     in Node
          { nid = n.nid,
            incoming = withLabels n.incoming,
            outgoing = withLabels n.outgoing,
            augmentation = n.augmentation
          }
  where
    labelIds = Set.map \c -> c.transition.nid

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
    known <- labelsWith fetch n
    readIORef asked `shouldReturn` [setFromList [smallNID 1, smallNID 2]]
    map (.transition.augmentation) (toList known.outgoing) `shouldBe` ["", "two"]
    map (.transition.augmentation) (toList known.incoming) `shouldBe` ["two"]

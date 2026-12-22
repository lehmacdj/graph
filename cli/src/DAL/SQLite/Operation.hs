-- | What the local store ("DAL.SQLite.Database") and the operations of the
-- synced one ("DAL.Log.Operation") share: tags, the hybrid logical clock, and
-- reading the fields of operations. And 'Action', which only the local store
-- uses.
module DAL.SQLite.Operation
  ( -- * Tags and clocks
    Tag (..),
    Hlc (..),
    nextHlc,
    maxCounter,

    -- * Changes
    Action (..),

    -- * Fields of operations
    uint,
    int63,
    sequenceNumber,
    deviceId,
    nid,

    -- * Tests
    spec_nextHlc,
  )
where

import DAL.SQLite.CBOR
import Data.List (scanl)
import Models.Edge
import Models.NID
import MyPrelude
import Utils.Base62 (isBase62Char)
import Utils.Testing.External

-- | What identifies an add action: the operation's device and sequence
-- number, and the action's index in it. Tags are ordered as removed tags
-- are listed: by the device's bytes, then the sequence number, then the
-- index.
data Tag = Tag ByteString Int64 Int64
  deriving stock (Eq, Ord, Show, Generic)

-- | A timestamp of the hybrid logical clock: milliseconds since the epoch,
-- and a counter below 2^32
data Hlc = Hlc Int64 Int64
  deriving stock (Eq, Ord, Show, Generic)

-- | The timestamp of a local event, given the physical clock, after the
-- given one
nextHlc :: Int64 -> Hlc -> Hlc
nextHlc now (Hlc wall counter)
  | now > wall = Hlc now 0
  | counter >= maxCounter = Hlc (wall + 1) 0
  | otherwise = Hlc wall (counter + 1)

maxCounter :: Int64
maxCounter = 0xffffffff

-- | A change, as an action of an operation
data Action
  = AddEdge (Edge Text)
  | -- | with the tags of the edge that it removes
    RemoveEdge (Edge Text) [Tag]
  | AddNode NID
  | -- | with the node's tags that it removes
    RemoveNode NID [Tag]
  | -- | the hash and the size of the node's new data, or none
    SetData NID (Maybe (ByteString, Int64))
  deriving stock (Eq, Show, Generic)

uint :: CBOR -> Either Text Word64
uint = \case
  CUInt n -> Right n
  _ -> Left "it is not an unsigned integer"

-- | An unsigned integer below 2^63, which SQLite's integers hold
int63 :: CBOR -> Either Text Int64
int63 v = do
  n <- uint v
  when (n > fromIntegral (maxBound :: Int64)) $ Left "it is not below 2^63"
  pure (fromIntegral n)

sequenceNumber :: CBOR -> Either Text Int64
sequenceNumber v = do
  n <- int63 v
  when (n == 0) $ Left "it is 0, and seqs start at 1"
  pure n

deviceId :: CBOR -> Either Text ByteString
deviceId = \case
  CBytes d | length d == 16 -> Right d
  _ -> Left "it is not 16 bytes"

nid :: CBOR -> Either Text NID
nid = \case
  CText t
    | length t == nidDigits && all isBase62Char t -> Right (unsafeNID t)
  _ -> Left "it is not a node id (12 base 62 digits)"

spec_nextHlc :: Spec
spec_nextHlc = do
  it "takes the physical clock when it is ahead" $
    nextHlc 10 (Hlc 5 3) `shouldBe` Hlc 10 0
  it "counts on when the physical clock is behind or the same" do
    nextHlc 5 (Hlc 5 3) `shouldBe` Hlc 5 4
    nextHlc 4 (Hlc 5 3) `shouldBe` Hlc 5 4
  it "moves the wall clock on when the counter would overflow" $
    nextHlc 4 (Hlc 5 0xffffffff) `shouldBe` Hlc 6 0
  let clocks = do
        now <- choose (0, 2000)
        wall <- choose (0, 2000)
        counter <- oneof [choose (0, 5), choose (maxCounter - 2, maxCounter)]
        pure (now, Hlc wall counter)
  it "always moves the clock on, and never behind the physical clock" $
    forAll clocks \(now, clock@(Hlc _ _)) ->
      let next@(Hlc wall counter) = nextHlc now clock
       in next > clock && wall >= now && counter <= maxCounter && counter >= 0
  it "gives a later timestamp to every later event" $
    forAll (listOf (choose (0, 50))) \nows ->
      let stamps = drop 1 (scanl (flip nextHlc) (Hlc 0 0) nows)
       in and (zipWith (<) stamps (drop 1 stamps))

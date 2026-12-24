-- | Tags, the hybrid logical clock, and reading the fields of operations
module DAL.SQLite.Operation
  ( -- * Tags and clocks
    Tag (..),
    Hlc (..),
    nextHlc,
    maxCounter,

    -- * Fields of operations
    int63,
    wallTime,
    bytesOf,
    nid,

    -- * Tests
    spec_nextHlc,
  )
where

import DAL.SQLite.CBOR
import Data.List (scanl)
import Models.NID
import MyPrelude
import Utils.Base62 (isBase62Char)
import Utils.Testing.External

-- | What names what an action created, in the tables of a database: the
-- number that the change has there ("DAL.Log.Database"), and the action's index
-- in it. The number never changes, so a tag can be kept for a later
-- transaction.
data Tag = Tag Int64 Int64
  deriving stock (Eq, Ord, Show, Generic)

-- | A timestamp of the hybrid logical clock: milliseconds since the epoch,
-- negative before it, and a counter below 2^32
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

-- | An unsigned integer below 2^63, which SQLite's integers hold
int63 :: CBOR -> Either Text Int64
int63 = \case
  CUInt n
    | n > fromIntegral (maxBound :: Int64) -> Left "it is not below 2^63"
    | otherwise -> Right (fromIntegral n)
  _ -> Left "it is not an unsigned integer"

-- | A wall time, the only kind of integer that can be negative
wallTime :: CBOR -> Either Text Int64
wallTime = \case
  CNegative n
    | n <= fromIntegral (maxBound :: Int64) -> Right (-1 - fromIntegral n)
    | otherwise -> Left "it is below -2^63"
  v -> int63 v

-- | This many bytes
bytesOf :: Int -> CBOR -> Either Text ByteString
bytesOf size = \case
  CBytes b | length b == size -> Right b
  _ -> Left ("it is not " <> tshow size <> " bytes")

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

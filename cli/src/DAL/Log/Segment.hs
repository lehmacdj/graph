-- | Segments of the design to build
-- (docs/storage-sync-next/object-storage.md, "Segments"): the changes at
-- consecutive positions of one device's log in object storage, which only the
-- sync engine reads. The CLI has them for the tests of the format.
module DAL.Log.Segment
  ( SegmentName (..),
    HeldSegment (..),
    SegmentVerdict (..),
    encodeSegment,
    readSegment,
  )
where

import DAL.Log.Items
import DAL.Log.Operation
import DAL.SQLite.CBOR
import DAL.SQLite.Operation (bytesOf, int63)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as L
import MyPrelude

-- | What a segment's name says besides its tag: the device whose log it is in,
-- and its first and last position
data SegmentName = SegmentName
  { device :: ByteString,
    firstPosition :: Int64,
    lastPosition :: Int64
  }
  deriving stock (Eq, Show, Generic)

-- | A segment of the same log whose changes another one holds too: its first
-- and last position and the tag prefix of its name
data HeldSegment = HeldSegment Int64 Int64 ByteString
  deriving stock (Eq, Show, Generic)

data SegmentVerdict
  = -- | with the segments that it holds, and its operations, each with its
    -- bytes. A reader skips one that has no id ('NoId').
    ValidSegment [HeldSegment] [(Verdict, LByteString)]
  | -- | a newer program wrote it: an upgrade is needed
    NewerSegment Word64
  | InvalidSegment Text
  deriving stock (Eq, Show, Generic)

-- | The segment of the graph with this name, the segments that it holds, in
-- order, and the bytes of its operations
encodeSegment :: ByteString -> SegmentName -> [HeldSegment] -> [LByteString] -> LByteString
encodeSegment graph name held operations =
  Builder.toLazyByteString $
    encodeHead 4 7
      <> foldMap
        (Builder.byteString . encodeCBOR)
        [ CUInt 1,
          CBytes graph,
          CBytes name.device,
          position name.firstPosition,
          position name.lastPosition,
          CArray (map heldCBOR held)
        ]
      <> encodeHead 4 (fromIntegral (length operations))
      <> foldMap
        (\op -> encodeHead 2 (fromIntegral (L.length op)) <> Builder.lazyByteString op)
        operations

position :: Int64 -> CBOR
position = CUInt . fromIntegral

heldCBOR :: HeldSegment -> CBOR
heldCBOR (HeldSegment start end tag) = CArray [position start, position end, CBytes tag]

-- | What the bytes are, given the graph that they should belong to and the name
-- that they were read under. The format version comes first: nothing else of a
-- segment of another version is looked at.
readSegment :: ByteString -> SegmentName -> LByteString -> SegmentVerdict
readSegment graph name bytes = either InvalidSegment id do
  (count, i) <- takeHead 4 (input itemCap bytes) >>= (`onNothing` Left "it is not an array")
  when (count == 0) $ Left "it has no format version"
  (version, i) <- takeHead 0 i >>= (`onNothing` Left "it has no format version")
  if version /= 1
    then pure (NewerSegment version)
    else do
      when (L.length bytes > maximumSize) $ Left "it is larger than 4 GiB"
      when (count /= 7) $ Left "it is not an array of seven items"
      i <- expect (CBytes graph) "it belongs to another graph" i
      i <- expect (CBytes name.device) "its name gives another device" i
      i <- expect (position name.firstPosition) "its name gives another first position" i
      i <- expect (position name.lastPosition) "its name gives another last position" i
      when (name.firstPosition < 1 || name.firstPosition > name.lastPosition) $
        Left "its positions are not a range"
      (heldCount, i) <-
        takeHead 4 i >>= (`onNothing` Left "the segments that it holds are not an array")
      (held, i) <- takeHeld heldCount Nothing i
      (operationCount, i) <-
        takeHead 4 i >>= (`onNothing` Left "its operations are not an array")
      ValidSegment held <$> operations operationCount i
  where
    maximumSize = 4 * 1024 * 1024 * 1024

    expect :: CBOR -> Text -> Input -> Either Text Input
    expect expected e i = do
      (found, after) <- takeItem 1 i
      when (found /= expected) $ Left e
      pure after

    -- given the encoding of the one before, which the next one must follow
    takeHeld :: Word64 -> Maybe ByteString -> Input -> Either Text ([HeldSegment], Input)
    takeHeld 0 _ i = pure ([], i)
    takeHeld count previous i = do
      ((found, encoding), i) <- takeItemWithEncoding 2 i
      held@(HeldSegment start end _) <- case found of
        CArray [start, end, tag] -> HeldSegment <$> int63 start <*> int63 end <*> bytesOf 16 tag
        _ -> Left "a segment that it holds is not two positions and a tag"
      when (maybe False (>= encoding) previous) $
        Left "the segments that it holds are not in order, each once"
      when (start < name.firstPosition || start > end || end > name.lastPosition) $
        Left "a segment that it holds has positions that are not among its own"
      first (held :) <$> takeHeld (count - 1) (Just encoding) i

    operations :: Word64 -> Input -> Either Text [(Verdict, LByteString)]
    operations 0 i = do
      unless (atEnd i) $ Left "there are bytes after its end"
      pure []
    operations count i = do
      (size, i) <- takeHead 2 i >>= (`onNothing` Left "an operation is not bytes")
      (op, i) <- takeSlice size i `onNothing` Left "an operation is cut off"
      ((checkOperation op, op) :) <$> operations (count - 1) i

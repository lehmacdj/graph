-- | Segments of the design to build
-- (docs/storage-sync-next/object-storage.md, "Segments"): the changes at
-- consecutive positions of one device's log in object storage, which only the
-- sync engine reads. The CLI has them for the tests of the format.
module DAL.Log.Segment
  ( SegmentName (..),
    SegmentVerdict (..),
    encodeSegment,
    readSegment,
  )
where

import DAL.Log.Items
import DAL.Log.Operation
import DAL.SQLite.CBOR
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

data SegmentVerdict
  = -- | with its operations, each with its bytes. A reader skips one that has
    -- no id ('NoId').
    ValidSegment [(Verdict, LByteString)]
  | -- | a newer program wrote it: an upgrade is needed
    NewerSegment Word64
  | InvalidSegment Text
  deriving stock (Eq, Show, Generic)

-- | The segment of the graph with this name and the bytes of its operations
encodeSegment :: ByteString -> SegmentName -> [LByteString] -> LByteString
encodeSegment graph name operations =
  Builder.toLazyByteString $
    encodeHead 4 6
      <> foldMap
        (Builder.byteString . encodeCBOR)
        [ CUInt 1,
          CBytes graph,
          CBytes name.device,
          position name.firstPosition,
          position name.lastPosition
        ]
      <> encodeHead 4 (fromIntegral (length operations))
      <> foldMap
        (\op -> encodeHead 2 (fromIntegral (L.length op)) <> Builder.lazyByteString op)
        operations

position :: Int64 -> CBOR
position = CUInt . fromIntegral

-- | What the bytes are, given the graph that they should belong to and the name
-- that they were read under. The format version comes first: nothing else of a
-- segment of another version is looked at.
readSegment :: ByteString -> SegmentName -> LByteString -> SegmentVerdict
readSegment graph name bytes = either InvalidSegment id do
  (count, afterCount) <- takeHead 4 (input itemCap bytes) >>= (`onNothing` Left "it is not an array")
  when (count == 0) $ Left "it has no format version"
  (version, afterVersion) <- takeHead 0 afterCount >>= (`onNothing` Left "it has no format version")
  if version /= 1
    then pure (NewerSegment version)
    else do
      when (L.length bytes > maximumSize) $ Left "it is larger than 4 GiB"
      when (count /= 6) $ Left "it is not an array of six items"
      afterGraph <- expect (CBytes graph) "it belongs to another graph" afterVersion
      afterDevice <- expect (CBytes name.device) "its name gives another device" afterGraph
      afterFirst <- expect (position name.firstPosition) "its name gives another first position" afterDevice
      afterLast <- expect (position name.lastPosition) "its name gives another last position" afterFirst
      when (name.firstPosition < 1 || name.firstPosition > name.lastPosition) $
        Left "its positions are not a range"
      (operationCount, afterHead) <-
        takeHead 4 afterLast >>= (`onNothing` Left "its operations are not an array")
      ValidSegment <$> operations operationCount afterHead
  where
    maximumSize = 4 * 1024 * 1024 * 1024

    expect :: CBOR -> Text -> Input -> Either Text Input
    expect expected e i = do
      (found, after) <- takeItem 1 i
      when (found /= expected) $ Left e
      pure after

    operations :: Word64 -> Input -> Either Text [(Verdict, LByteString)]
    operations 0 i = do
      unless (atEnd i) $ Left "there are bytes after its end"
      pure []
    operations count i = do
      (size, afterHead) <- takeHead 2 i >>= (`onNothing` Left "an operation is not bytes")
      (op, afterOperation) <- takeSlice size afterHead `onNothing` Left "an operation is cut off"
      ((checkOperation op, op) :) <$> operations (count - 1) afterOperation

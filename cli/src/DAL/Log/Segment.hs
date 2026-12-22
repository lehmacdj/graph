-- | Segments of the design to build
-- (docs/storage-sync-next/object-storage.md, "Segments"): consecutive
-- operations of one device, as an object in object storage (which only the
-- sync engine reads) or a file of a log export holds them.
module DAL.Log.Segment
  ( SegmentVerdict (..),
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

data SegmentVerdict
  = -- | with its operations in order, each with its bytes
    ValidSegment [(Verdict, LByteString)]
  | -- | a newer program wrote it: an upgrade is needed
    NewerSegment Word64
  | InvalidSegment Text
  deriving stock (Eq, Show, Generic)

-- | The segment of the graph and device whose operations, given as their
-- bytes, follow each other from this seq. There must be at least one.
encodeSegment :: ByteString -> ByteString -> Int64 -> [LByteString] -> LByteString
encodeSegment graph device start operations =
  Builder.toLazyByteString $
    encodeHead 4 6
      <> foldMap
        (Builder.byteString . encodeCBOR)
        [ CUInt 1,
          CBytes graph,
          CBytes device,
          CUInt (fromIntegral start),
          CUInt (fromIntegral start + count - 1)
        ]
      <> encodeHead 4 count
      <> foldMap
        (\op -> encodeHead 2 (fromIntegral (L.length op)) <> Builder.lazyByteString op)
        operations
  where
    count = fromIntegral (length operations)

-- | What the bytes are, given the graph that they should belong to and the
-- device and the first and last seq that their name has
readSegment ::
  ByteString -> ByteString -> (Word64, Word64) -> LByteString -> SegmentVerdict
readSegment graph device (start, end) bytes
  | L.length bytes > maximumSize = InvalidSegment "it is larger than 4 GiB"
  | otherwise = either InvalidSegment id do
      (count, i) <- takeHead 4 (input itemCap bytes) >>= (`onNothing` Left "it is not an array")
      when (count == 0) $ Left "it has no format version"
      (version, i) <- takeHead 0 i >>= (`onNothing` Left "it has no format version")
      when (version >= limit) $ Left "its format version is not below 2^63"
      if version /= 1
        then pure (NewerSegment version)
        else do
          when (count /= 6) $ Left "it is not an array of six items"
          i <- expect (CBytes graph) "it belongs to another graph" i
          i <- expect (CBytes device) "its name gives another device" i
          i <- expect (CUInt start) "its name gives another range" i
          i <- expect (CUInt end) "its name gives another range" i
          when (start < 1 || start > end || end >= limit) $ Left "its range is not a range of seqs"
          (operationCount, i) <-
            takeHead 4 i >>= (`onNothing` Left "its operations are not an array")
          when (operationCount /= end - start + 1) $
            Left "it doesn't hold one operation for each seq"
          ValidSegment <$> operations start i
  where
    limit = 2 ^ (63 :: Int) :: Word64
    maximumSize = 4 * 1024 * 1024 * 1024

    expect :: CBOR -> Text -> Input -> Either Text Input
    expect expected e i = do
      (found, after) <- takeItem 1 i
      when (found /= expected) $ Left e
      pure after

    operations :: Word64 -> Input -> Either Text [(Verdict, LByteString)]
    operations s i
      | s > end = do
          unless (atEnd i) $ Left "there are bytes after its end"
          pure []
      | otherwise = do
          (size, i) <- takeHead 2 i >>= (`onNothing` Left (which <> " is not bytes"))
          (op, i) <- takeSlice size i `onNothing` Left (which <> " is cut off")
          let verdict = checkOperation op
          when (verdictId verdict /= Just (device, fromIntegral s)) $
            Left ("something else is where " <> which <> " belongs")
          ((verdict, op) :) <$> operations (s + 1) i
      where
        which = "operation " <> tshow s

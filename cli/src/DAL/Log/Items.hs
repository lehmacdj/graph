-- | Reading CBOR items one after another from bytes that may be too large to
-- hold at once (docs/storage-sync-next/operations.md, "Decoding"): each item
-- is decoded from a window of the next bytes, as many as the item cap.
module DAL.Log.Items
  ( Input,
    input,
    unread,
    itemCap,
    takeItem,
    takeItemWithEncoding,
    takeHead,
    takeSlice,
    atEnd,
    bytesTaken,
  )
where

import DAL.SQLite.CBOR
import Data.Bits (shiftR)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import MyPrelude

-- | The bytes that haven't been read
data Input = Input
  { -- | the largest item, which is also the most that the window holds
    cap :: Int,
    -- | the next bytes
    window :: ByteString,
    -- | those after the window
    rest :: ~LByteString,
    -- | how many bytes were in the window so far
    seen :: Int64
  }

-- | The largest item, encoded: 4 MiB minus 64 KiB (permanent for @ops/v1/@)
itemCap :: Int
itemCap = 4 * 1024 * 1024 - 64 * 1024

-- | Bytes to read, with the item cap that they are read with (only tests
-- choose another one than 'itemCap')
input :: Int -> LByteString -> Input
input cap rest = Input {cap, window = mempty, rest, seen = 0}

unread :: Input -> LByteString
unread i = L.fromStrict i.window <> i.rest

-- | The same bytes, with as many in the window as it can hold, or nothing if
-- it holds them already
refilled :: Input -> Maybe Input
refilled i
  | length i.window >= i.cap || L.null i.rest = Nothing
  | otherwise =
      let (next, after) = L.splitAt (fromIntegral i.cap) (unread i)
          window = toStrict next
       in Just i {window, rest = after, seen = i.seen + fromIntegral (length window - length i.window)}

-- | Decode the start of the window, and again with a full window if that
-- fails, since the window may have ended too early
decoding :: (ByteString -> Either Text (a, ByteString)) -> Input -> Either Text (a, Input)
decoding decode i = case decode i.window of
  Right (value, window) -> Right (value, i {window})
  Left e -> case refilled i of
    Just full -> decoding decode full
    Nothing
      | L.null i.rest -> Left e
      | otherwise ->
          Left $ "not an item of at most " <> tshow i.cap <> " bytes: " <> e

-- | The next item, which is in this many arrays, maps and tags
takeItem :: Int -> Input -> Either Text (CBOR, Input)
takeItem depth = decoding (decodeItem depth)

-- | The next item with its encoding
takeItemWithEncoding :: Int -> Input -> Either Text ((CBOR, ByteString), Input)
takeItemWithEncoding depth = decoding \bytes -> do
  (value, after) <- decodeItem depth bytes
  pure ((value, B.take (length bytes - length after) bytes), after)

-- | The argument of the next item's head and what follows the head, if the
-- item has this major type (not 7)
takeHead :: Word8 -> Input -> Either Text (Maybe (Word64, Input))
takeHead major i = case B.uncons i.window of
  Just (initial, _)
    | shiftR initial 5 == major ->
        Just <$> decoding (fmap (\(_, n, after) -> (n, after)) . decodeHead) i
    | otherwise -> Right Nothing
  Nothing -> maybe (Right Nothing) (takeHead major) (refilled i)

-- | The next bytes, as many as given, if there are as many
takeSlice :: Word64 -> Input -> Maybe (LByteString, Input)
takeSlice count i
  -- the window stays, since filling it copies as much as it holds
  | count <= fromIntegral (length i.window) =
      let (within, window) = B.splitAt (fromIntegral count) i.window
       in Just (L.fromStrict within, i {window})
  | count > fromIntegral (maxBound :: Int64) = Nothing
  | L.length slice < fromIntegral count = Nothing
  | otherwise = Just (slice, input i.cap after)
  where
    (slice, after) = L.splitAt (fromIntegral count) (unread i)

atEnd :: Input -> Bool
atEnd i = null i.window && L.null i.rest

-- | How many of the bytes have been read
bytesTaken :: Input -> Int64
bytesTaken i = i.seen - fromIntegral (length i.window)

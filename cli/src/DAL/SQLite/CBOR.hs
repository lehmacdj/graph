-- | CBOR (RFC 8949) in its deterministic encoding (section 4.2.1), as
-- operations are encoded (docs/storage-sync-next/operations.md).
--
-- 'decodeCBOR' is the first phase of decoding an operation: it accepts
-- exactly the bytes that are one deterministically encoded item, of any
-- type, nested at most 'maximumDepth' deep, and refuses everything else.
-- What the item means is for the second phase ("DAL.SQLite.Operation").
-- Version 1 of the format writes only unsigned integers, byte and text
-- strings, arrays, maps with unsigned-integer keys and @null@; the other
-- types can only be in values that a reader doesn't know, which it keeps
-- as they are ('encodeCBOR' gives back the bytes that were decoded).
module DAL.SQLite.CBOR
  ( CBOR (..),
    encodeCBOR,
    encodeHead,
    decodeCBOR,
    decodeItem,
    decodeHead,
    maximumDepth,
    spec_cbor,
  )
where

import Data.Bits (complement, countTrailingZeros, shiftL, shiftR, (.&.), (.|.))
import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as Builder
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word16)
import GHC.Float
  ( castDoubleToWord64,
    castFloatToWord32,
    castWord64ToDouble,
    double2Float,
    float2Double,
  )
import MyPrelude
import Utils.Testing.External hiding ((.&.))

data CBOR
  = CUInt Word64
  | -- | the integer −1 − n
    CNegative Word64
  | CBytes ByteString
  | CText Text
  | CArray [CBOR]
  | -- | (the encoding orders the keys by the bytes of their encodings)
    CMap (Map CBOR CBOR)
  | CTag Word64 CBOR
  | -- | a simple value other than @null@: 20 is false, 21 true, 23
    -- undefined
    CSimple Word8
  | -- | the bits of a half-precision float
    CFloat16 Word16
  | CFloat32 Word32
  | CFloat64 Word64
  | CNull
  deriving stock (Eq, Ord, Show, Generic)

-- | How many arrays, maps and tags may be nested in each other (an
-- operation nests five deep)
maximumDepth :: Int
maximumDepth = 16

-- | The deterministic encoding: arguments in their shortest form, definite
-- lengths, map keys in the order of the bytes of their encodings. A float
-- is written in the width that it has.
encodeCBOR :: CBOR -> ByteString
encodeCBOR = toStrict . Builder.toLazyByteString . go
  where
    go = \case
      CUInt n -> encodeHead 0 n
      CNegative n -> encodeHead 1 n
      CBytes b -> encodeHead 2 (fromIntegral (length b)) <> Builder.byteString b
      CText t ->
        let b = encodeUtf8 t
         in encodeHead 3 (fromIntegral (length b)) <> Builder.byteString b
      CArray items -> encodeHead 4 (fromIntegral (length items)) <> foldMap go items
      CMap entries ->
        encodeHead 5 (fromIntegral (length entries))
          <> foldMap
            (\(k, v) -> Builder.byteString k <> go v)
            (sortOn fst [(encodeCBOR k, v) | (k, v) <- mapToList entries])
      CTag t value -> encodeHead 6 t <> go value
      CSimple s
        | s < 24 -> Builder.word8 (0xe0 .|. s)
        | otherwise -> Builder.word8 0xf8 <> Builder.word8 s
      CFloat16 bits -> Builder.word8 0xf9 <> Builder.word16BE bits
      CFloat32 bits -> Builder.word8 0xfa <> Builder.word32BE bits
      CFloat64 bits -> Builder.word8 0xfb <> Builder.word64BE bits
      CNull -> Builder.word8 0xf6

-- | The head of an item of this major type (not 7) with this argument, such
-- as an array's number of elements
encodeHead :: Word8 -> Word64 -> Builder.Builder
encodeHead major n
  | n < 24 = Builder.word8 (initial (fromIntegral n))
  | n < 0x100 = Builder.word8 (initial 24) <> Builder.word8 (fromIntegral n)
  | n < 0x10000 = Builder.word8 (initial 25) <> Builder.word16BE (fromIntegral n)
  | n < 0x100000000 = Builder.word8 (initial 26) <> Builder.word32BE (fromIntegral n)
  | otherwise = Builder.word8 (initial 27) <> Builder.word64BE n
  where
    initial info = shiftL major 5 .|. info

-- | The item that the bytes are, or why they are not one
decodeCBOR :: ByteString -> Either Text CBOR
decodeCBOR bytes =
  item 0 bytes >>= \case
    (value, rest)
      | null rest -> Right value
      | otherwise ->
          Left $ tshow (length rest) <> " bytes after the item"

-- | The first item of the bytes, which is in this many arrays, maps and tags,
-- and the bytes after it
decodeItem :: Int -> ByteString -> Either Text (CBOR, ByteString)
decodeItem = item

-- | Only the head of the first item of the bytes: its major type (not 7), its
-- argument, and the bytes after the head
decodeHead :: ByteString -> Either Text (Word8, Word64, ByteString)
decodeHead bytes = do
  (initial, afterInitial) <-
    B.uncons bytes `onNothing` Left "the bytes end before an item"
  (n, rest) <- argument (initial .&. 0x1f) afterInitial
  pure (shiftR initial 5, n, rest)

-- | An item at the depth (how many arrays, maps and tags it is in), and the
-- bytes after it
item :: Int -> ByteString -> Either Text (CBOR, ByteString)
item depth bytes = do
  (initial, afterInitial) <-
    B.uncons bytes `onNothing` Left "the bytes end before an item"
  let major = shiftR initial 5
      info = initial .&. 0x1f
  when (major `elem` [4, 5, 6] && depth >= maximumDepth) . Left $
    "arrays, maps and tags nested more than " <> tshow maximumDepth <> " deep"
  if major == 7
    then simple info afterInitial
    else do
      (n, rest) <- argument info afterInitial
      case major of
        0 -> Right (CUInt n, rest)
        1 -> Right (CNegative n, rest)
        2 -> first CBytes <$> takeBytes n rest
        3 -> do
          (b, rest') <- takeBytes n rest
          t <- first (const "text that is not UTF-8") (decodeUtf8' b)
          Right (CText t, rest')
        4 -> first (CArray . reverse) <$> items n [] rest
        5 -> first (CMap . mapFromList) <$> entries n Nothing [] rest
        _ -> first (CTag n) <$> item (depth + 1) rest
  where
    items :: Word64 -> [CBOR] -> ByteString -> Either Text ([CBOR], ByteString)
    items 0 sofar rest = Right (sofar, rest)
    items n sofar rest = do
      (x, rest') <- item (depth + 1) rest
      items (n - 1) (x : sofar) rest'
    -- with the encoding of the key before, which the next one's must
    -- follow
    entries ::
      Word64 ->
      Maybe ByteString ->
      [(CBOR, CBOR)] ->
      ByteString ->
      Either Text ([(CBOR, CBOR)], ByteString)
    entries 0 _ sofar rest = Right (sofar, rest)
    entries n previous sofar rest = do
      (key, afterKey) <- item (depth + 1) rest
      let encoded = take (length rest - length afterKey) rest
      for_ previous \p -> do
        when (encoded == p) . Left $ "the map key " <> tshow key <> " twice"
        when (encoded < p) . Left $
          "the map key "
            <> tshow key
            <> " after a key whose encoding is bytewise greater"
      (value, rest') <- item (depth + 1) afterKey
      entries (n - 1) (Just encoded) ((key, value) : sofar) rest'

-- | An item of major type 7 with this additional information: a simple
-- value or a float, which must have its shortest form
simple :: Word8 -> ByteString -> Either Text (CBOR, ByteString)
simple info bytes
  | info == 22 = Right (CNull, bytes)
  | info < 24 = Right (CSimple info, bytes)
  | info == 24 = do
      (s, rest) <-
        B.uncons bytes `onNothing` Left "the bytes end inside of a simple value"
      when (s < 32) . Left $
        "the simple value " <> tshow s <> " in two bytes, which isn't well-formed"
      Right (CSimple s, rest)
  | info == 25 = first (CFloat16 . fromIntegral) <$> bits 2
  | info == 26 = do
      (b, rest) <- bits 4
      let f = fromIntegral b
      when (fitsHalf f) $ Left "a float in more bytes than it needs"
      Right (CFloat32 f, rest)
  | info == 27 = do
      (b, rest) <- bits 8
      when (fitsSingle b) $ Left "a float in more bytes than it needs"
      Right (CFloat64 b, rest)
  | info == 31 = Left "a break code outside of an indefinite-length item"
  | otherwise = Left $ "the reserved additional information " <> tshow info
  where
    bits :: Int -> Either Text (Word64, ByteString)
    bits count = do
      let (b, rest) = B.splitAt count bytes
      when (length b < count) $ Left "the bytes end inside of a float"
      Right (B.foldl' (\acc w -> shiftL acc 8 .|. fromIntegral w) 0 b, rest)

-- | Whether a double has exactly the value of a single-precision float, so
-- that its encoding is not the shortest. A NaN is decided on its bits, since
-- converting a signalling NaN quiets it: it fits when the 29 bits of its
-- mantissa that single precision drops are zero.
fitsSingle :: Word64 -> Bool
fitsSingle bits
  | isNaN double = bits .&. (shiftL 1 29 - 1) == 0
  | otherwise =
      castDoubleToWord64 (float2Double (double2Float double)) == bits
  where
    double = castWord64ToDouble bits

-- | Whether a single-precision float has exactly the value of a
-- half-precision one, so that its encoding is not the shortest. A NaN (or
-- an infinity) fits when the 13 bits of its mantissa that half precision
-- drops are zero.
fitsHalf :: Word32 -> Bool
fitsHalf bits
  | biased == 0xff = mantissa .&. lowBits 13 == 0
  | biased == 0 = mantissa == 0
  | unbiased >= -14 && unbiased <= 15 = mantissa .&. lowBits 13 == 0
  -- a subnormal half, a multiple of 2^-24: the value is (2^23 + mantissa)
  -- times 2^(unbiased - 23)
  | unbiased >= -24 && unbiased < -14 =
      countTrailingZeros (mantissa .|. shiftL 1 23) >= -(unbiased + 1)
  | otherwise = False
  where
    biased = shiftR bits 23 .&. 0xff
    mantissa = bits .&. lowBits 23
    unbiased = fromIntegral biased - 127 :: Int
    lowBits :: Int -> Word32
    lowBits n = complement (shiftL (complement 0) n)

-- | The argument of an item's head, which the additional information says
-- how to read, and the bytes after it. It must be in its shortest form.
argument :: Word8 -> ByteString -> Either Text (Word64, ByteString)
argument info bytes
  | info < 24 = Right (fromIntegral info, bytes)
  | info == 24 = following 1 24
  | info == 25 = following 2 0x100
  | info == 26 = following 4 0x10000
  | info == 27 = following 8 0x100000000
  | info == 31 = Left "an indefinite length, which the deterministic encoding doesn't use"
  | otherwise = Left $ "the reserved additional information " <> tshow info
  where
    following count smallest = do
      let (b, rest) = B.splitAt count bytes
      when (length b < count) $ Left "the bytes end inside of an argument"
      let n = B.foldl' (\acc w -> shiftL acc 8 .|. fromIntegral w) 0 b
      when (n < smallest) . Left $
        "the argument " <> tshow n <> " in more bytes than it needs"
      Right (n, rest)

-- | The first n bytes, and those after them
takeBytes :: Word64 -> ByteString -> Either Text (ByteString, ByteString)
takeBytes n bytes
  | n > fromIntegral (length bytes) = Left "the bytes end inside of a string"
  | otherwise = Right (B.splitAt (fromIntegral n) bytes)

spec_cbor :: Spec
spec_cbor = do
  let roundTrips :: CBOR -> Expectation
      roundTrips value = decodeCBOR (encodeCBOR value) `shouldBe` Right value
  it "encodes integers in their shortest form" do
    map (encodeCBOR . CUInt) [0, 23, 24, 255, 256, 65535, 65536, 0xffffffff, 0x100000000]
      `shouldBe` [ "\x00",
                   "\x17",
                   "\x18\x18",
                   "\x18\xff",
                   "\x19\x01\x00",
                   "\x19\xff\xff",
                   "\x1a\x00\x01\x00\x00",
                   "\x1a\xff\xff\xff\xff",
                   "\x1b\x00\x00\x00\x01\x00\x00\x00\x00"
                 ]
  it "decodes what it encodes" do
    roundTrips (CMap (mapFromList [(CUInt 0, CUInt 1), (CUInt 300, CArray [CNull, CText "é", CBytes "\0"])]))
    roundTrips (CUInt maxBound)
    roundTrips (CMap (mapFromList [(CText "a", CSimple 21), (CUInt 1000, CTag 1 (CNegative 0))]))
    -- what a tag means doesn't matter, so a bignum may be small, padded or no
    -- number at all
    traverse_ roundTrips [CTag 2 (CBytes "\1"), CTag 3 (CBytes "\0\1"), CTag 2 (CText "a")]
  it "orders map keys by the bytes of their encodings" $
    encodeCBOR (CMap (mapFromList [(CText "a", CUInt 1), (CUInt 1000, CUInt 2)]))
      `shouldBe` "\xa2\x19\x03\xe8\x02\x61\x61\x01"
  it "nests arrays, maps and tags 16 deep, and no deeper" do
    let nested n = foldr (const (CArray . pure)) (CUInt 0) [1 .. n :: Int]
    roundTrips (nested 16)
    decodeCBOR (encodeCBOR (nested 17)) `shouldSatisfy` isLeft
    decodeCBOR (encodeCBOR (CTag 1 (nested 16))) `shouldSatisfy` isLeft
  it "takes a float only in its shortest form" do
    -- 1.0, 100000.0, 1.1, and 2^-24, the least half-precision subnormal
    traverse_
      roundTrips
      [ CFloat16 0x3c00,
        CFloat32 (castFloatToWord32 100000),
        CFloat64 (castDoubleToWord64 1.1),
        CFloat16 0x0001
      ]
    for_ [castFloatToWord32 1, 0x33800000] \f ->
      decodeCBOR (encodeCBOR (CFloat32 f)) `shouldSatisfy` isLeft
    decodeCBOR (encodeCBOR (CFloat64 (castDoubleToWord64 1.5))) `shouldSatisfy` isLeft

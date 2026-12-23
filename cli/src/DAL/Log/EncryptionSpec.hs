-- | The shared test vectors of the encryption of synced graphs,
-- docs/storage-sync-vectors/encryption.json, checked by an implementation of
-- docs/storage-sync-next/encryption.md of its own. Nothing but these tests uses
-- it: the CLI never talks to object storage, nor reads a key. It is here so that
-- the format is known to be described well enough to be built twice, and it
-- holds whole objects in memory.
module DAL.Log.EncryptionSpec where

import Crypto.Cipher.ChaChaPoly1305 qualified as ChaCha
import Crypto.Error (CryptoFailable (..))
import Crypto.Hash (SHA256)
import Crypto.KDF.HKDF qualified as HKDF
import Crypto.MAC.HMAC (HMAC, hmac)
import DAL.Log.Operation (contentHash)
import DAL.Log.Segment
import DAL.Log.VectorsSpec
import DAL.SQLite.CBOR
import Data.Aeson (Value (..))
import Data.Bits (countLeadingZeros, finiteBitSize, shiftL, shiftR, (.&.), (.|.))
import Data.ByteArray qualified as BA
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Text qualified as T
import MyPrelude hiding (at)
import Utils.Testing hiding ((.&.))

-- * Keys and names

-- | What is derived from a graph key
data Keys = Keys
  { graph :: ByteString,
    keyId :: ByteString,
    encryptionKey :: ByteString,
    nameKey :: ByteString
  }
  deriving stock (Eq, Show, Generic)

derivedFrom :: ByteString -> ByteString -> Keys
derivedFrom graph key =
  Keys
    { graph,
      keyId = derive "key id" 16,
      encryptionKey = derive "object encryption" 32,
      nameKey = derive "object names" 32
    }
  where
    derive info =
      HKDF.expand
        (HKDF.extract graph key :: HKDF.PRK SHA256)
        ("io.github.lehmacdj.graph v1 " <> info :: ByteString)

authenticate :: ByteString -> ByteString -> ByteString
authenticate key bytes = BA.convert (hmac key bytes :: HMAC SHA256)

data Kind = SegmentKind | BlobKind | StatusKind | DirectoryKind | SnapshotKind
  deriving stock (Eq, Show, Generic)

kindByte :: Kind -> Word8
kindByte = \case
  SegmentKind -> 1
  BlobKind -> 2
  StatusKind -> 5
  DirectoryKind -> 6
  SnapshotKind -> 7

-- | The tag of a content, or of a blob given its hash
tagOf :: Keys -> Kind -> ByteString -> ByteString
tagOf keys kind bytes = authenticate keys.nameKey (B.cons (kindByte kind) bytes)

-- * Envelopes

chunkSize, headerSize, authenticationSize :: Int
chunkSize = 65536
headerSize = 53
authenticationSize = 16

padme :: Word64 -> Word64
padme n = ((n + unit - 1) `div` unit) * unit
  where
    log2 x = finiteBitSize x - 1 - countLeadingZeros x
    e = log2 n
    unit = 1 `shiftL` (e - (log2 e + 1))

bigEndian :: Int -> Word64 -> ByteString
bigEndian size n =
  B.pack [if i >= 8 then 0 else fromIntegral (n `shiftR` (8 * i)) | i <- reverse [0 .. size - 1]]

fromBigEndian :: ByteString -> Word64
fromBigEndian = B.foldl' (\n b -> n `shiftL` 8 .|. fromIntegral b) 0

-- | The cipher for a chunk, with the header as the associated data
chunkCipher :: Keys -> ByteString -> Word64 -> Bool -> ChaCha.State
chunkCipher keys header i isLast = succeed do
  nonce <- ChaCha.nonce12 (bigEndian 11 i <> B.singleton (if isLast then 1 else 0))
  ChaCha.finalizeAAD . ChaCha.appendAAD header <$> ChaCha.initialize objectKey nonce
  where
    -- the kind and the salt
    objectKey =
      authenticate keys.encryptionKey (B.cons (B.index header 4) (B.drop 21 header))
    succeed = \case
      CryptoPassed a -> a
      CryptoFailed e -> error ("a key or nonce of the wrong size: " <> show e)

seal :: Keys -> Kind -> ByteString -> ByteString -> ByteString
seal keys kind salt content = B.concat (header : zipWith sealed [0 ..] chunks)
  where
    header = "gso" <> B.pack [1, kindByte kind] <> keys.keyId <> salt
    size = fromIntegral (length content)
    framed =
      bigEndian 8 size
        <> content
        <> B.replicate (fromIntegral (padme (size + 8) - size - 8)) 0
    chunks = inChunks chunkSize framed
    sealed i chunk =
      let (out, state) =
            ChaCha.encrypt chunk (chunkCipher keys header i (fromIntegral i == length chunks - 1))
       in out <> BA.convert (ChaCha.finalize state)

inChunks :: Int -> ByteString -> [ByteString]
inChunks size bytes
  | null bytes = []
  | otherwise = let (chunk, rest) = B.splitAt size bytes in chunk : inChunks size rest

-- | The content of the object with this name, or the step of "Opening an
-- envelope" that finds it to be junk
open :: Keys -> Text -> ByteString -> Either Int ByteString
open keys name object = do
  check 1 $ "gso" `B.isPrefixOf` object && length object >= headerSize + 8 + authenticationSize
  check 2 $ B.index object 3 == 1
  check 3 $ B.index object 4 == kindByte kind
  check 4 $ B.take 16 (B.drop 5 object) == keys.keyId
  let (header, body) = B.splitAt headerSize object
      sealed = inChunks (chunkSize + authenticationSize) body
      opened i chunk = do
        let (bytes, tag) = B.splitAt (length chunk - authenticationSize) chunk
            (out, state) =
              ChaCha.decrypt bytes (chunkCipher keys header i (fromIntegral i == length sealed - 1))
        -- a chunk that holds nothing can't be, since the padded length is what
        -- the chunks hold
        check 5 $ not (null bytes) && BA.constEq (ChaCha.finalize state) tag
        pure out
  framed <- B.concat <$> sequence (zipWith opened [0 ..] sealed)
  let padded = fromIntegral (length framed)
      size = fromBigEndian (B.take 8 framed)
      (content, padding) = B.splitAt (fromIntegral size) (B.drop 8 framed)
  check 5 $ padded >= 8 && size <= padded - 8 && padded == padme (size + 8) && B.all (== 0) padding
  check 6 $ case (kind, parts) of
    (SegmentKind, [_, _, _, file]) -> file `endsWithTag` ".seg" $ content
    (SnapshotKind, [_, _, file]) -> file `endsWithTag` ".snap" $ content
    (BlobKind, [_, _, tag]) -> tag == hexOf (tagOf keys BlobKind (contentHash content))
    (_, [_, _, device]) -> namesItself device content
    _ -> False
  pure content
  where
    check step condition = unless condition (Left step)
    parts = T.splitOn "/" name
    kind = case parts of
      ["devices", _, "directory"] -> DirectoryKind
      "devices" : _ -> StatusKind
      "ops" : _ -> SegmentKind
      "snapshots" : _ -> SnapshotKind
      _ -> BlobKind
    endsWithTag file extension content =
      ("-" <> hexOf (B.take 16 (tagOf keys kind content)) <> extension) `T.isSuffixOf` file
    -- a later version may have moved the ids
    namesItself device content = case decodeCBOR content of
      Right (CArray (CUInt 1 : CBytes graph : rest)) ->
        graph == keys.graph && case (kind, rest) of
          (StatusKind, CBytes d : _) -> hexOf d == device
          (StatusKind, _) -> False
          _ -> True
      Right (CArray (CUInt _ : _)) -> True
      _ -> False

hexOf :: ByteString -> Text
hexOf = decodeUtf8 . convertToBase Base16

-- * Key codes

keyAlphabet :: Text
keyAlphabet = "0123456789abcdefghjkmnpqrstvwxyz"

keyCode :: ByteString -> Text
keyCode key = "gk1-" <> intercalate "-" (T.chunksOf 5 (pack (map digit [0 .. 54])))
  where
    -- as one number, with the three spare bits
    bits = bytesToInteger (key <> B.take 2 (contentHash key)) `shiftL` 3 :: Integer
    digit i = T.index keyAlphabet (fromInteger ((bits `shiftR` (5 * (54 - i))) .&. 31))

bytesToInteger :: ByteString -> Integer
bytesToInteger = B.foldl' (\n b -> n `shiftL` 8 .|. toInteger b) 0

readKeyCode :: Text -> Maybe ByteString
readKeyCode code = do
  digits <- T.stripPrefix "gk1" (T.map mapped (T.filter (`notElem` ("- \t\r\n" :: String)) (toLower code)))
  guard (length digits == 55)
  values <- traverse (\c -> toInteger <$> T.findIndex (== c) keyAlphabet) (unpack digits :: String)
  let bits = foldl' (\n v -> n `shiftL` 5 .|. v) 0 values
      key = B.pack [fromInteger (bits `shiftR` (3 + 8 * i)) | i <- reverse [2 .. 33]]
  -- the check and the spare bits are right if the key has this very code
  guard (T.filter (/= '-') (keyCode key) == "gk1" <> digits)
  pure key
  where
    mapped = \case
      'i' -> '1'
      'l' -> '1'
      'o' -> '0'
      c -> c

-- * The vectors

test_encryptionVectors :: IO TestTree
test_encryptionVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/encryption.json"
  json <- readFile vectorsFile
  either (fail . ((vectorsFile <> ": ") <>)) pure do
    vectors <- eitherDecodeStrict json >>= object
    graphObject <- at "graph" vectors >>= object
    keys <- keysOf graphObject
    envelopes <- at "envelopes" vectors >>= list >>= traverse object
    sealed <- traverse (sealedVector keys) envelopes
    let objects = mapFromList [(name, bytes) | (name, bytes, _) <- sealed]
    refused <- at "refused" vectors >>= list >>= traverse (object >=> refusedVector keys objects)
    derivations <- (graphObject :) <$> (at "otherGraphs" vectors >>= list >>= traverse object)
    derived <- for derivations \o -> (@=?) <$> keysOf o <*> (derivedFrom <$> (at "id" o >>= hex) <*> (at "key" o >>= hex))
    padded <-
      at "padme" vectors >>= list >>= traverse (list >=> traverse integer)
    names <- at "names" vectors >>= object
    contentTags <- at "contentTags" names >>= list >>= traverse (object >=> contentTag keys)
    blobTags <-
      at "blobTags" names >>= list >>= traverse (object >=> \o -> tagged keys BlobKind <$> (at "hash" o >>= hex) <*> (at "tag" o >>= hex))
    codes <- at "keyCodes" vectors >>= object >>= keyCodeVectors
    pure $
      testGroup
        "encryption vectors"
        [ testCase "derived keys" (sequence_ derived),
          testCase "padded lengths" . for_ padded $ \case
            [n, expected] -> toInteger (padme (fromInteger n)) @?= expected
            other -> assertFailure ("not a pair: " <> show other),
          testCase "names" (sequence_ (contentTags <> blobTags)),
          testGroup "envelopes" [testCase (unpack name) t | (name, _, t) <- sealed],
          testGroup "refused" refused,
          testGroup "key codes" codes
        ]
  where
    keysOf o =
      Keys
        <$> (at "id" o >>= hex)
        <*> (at "keyId" o >>= hex)
        <*> (at "encryptionKey" o >>= hex)
        <*> (at "nameKey" o >>= hex)
    tagged keys kind bytes expected = tagOf keys kind bytes @?= expected
    contentTag keys o =
      tagged keys <$> (at "kind" o >>= kindNumbered) <*> (at "content" o >>= hex) <*> (at "tag" o >>= hex)

kindNumbered :: Value -> Reading Kind
kindNumbered v = do
  number <- integer v
  find ((== number) . toInteger . kindByte) [SegmentKind, BlobKind, StatusKind, DirectoryKind, SnapshotKind]
    `onNothing` Left ("an unknown kind: " <> show number)

-- | The name of the vector, its envelope as sealed here, and its test
sealedVector :: Keys -> JSONObject -> Reading (Text, ByteString, Assertion)
sealedVector keys o = do
  name <- at "name" o >>= text
  kind <- at "kind" o >>= kindNumbered
  salt <- at "salt" o >>= hex
  objectName <- at "objectName" o >>= text
  given <- at "content" o >>= object
  content <- case optionalAt "hex" given of
    Just v -> hex v
    Nothing -> patternOf <$> (at "patternLength" given >>= int64)
  size <- at "length" o >>= integer
  digest <- at "sha256" o >>= hex
  whole <- traverse hex (optionalAt "envelope" o)
  let envelope = seal keys kind salt content
  pure . (name,envelope,) $ do
    (toInteger (length envelope), contentHash envelope) @?= (size, digest)
    for_ whole (envelope @?=)
    (open keys objectName envelope == Right content) @? "it doesn't open to its content"

refusedVector :: Keys -> Map Text ByteString -> JSONObject -> Reading TestTree
refusedVector keys objects o = do
  name <- at "name" o >>= text
  objectName <- at "objectName" o >>= text
  outcome <- at "outcome" o >>= text
  bytes <- B.concat <$> (at "pieces" o >>= list >>= traverse (object >=> piece))
  let opened = open keys objectName bytes
  testCase (unpack name) <$> case outcome of
    "junk" -> do
      step <- at "step" o >>= integer
      pure (either (Just . toInteger) (const Nothing) opened @?= Just step)
    "invalid-segment" -> do
      (device, range) <- segmentNamed objectName `onNothing` Left "not the name of a segment"
      pure case readSegment keys.graph device range . L.fromStrict <$> opened of
        Right (InvalidSegment _) -> pure ()
        other -> assertFailure ("expected an invalid segment, got " <> show other)
    _ -> Left ("an unknown outcome: " <> unpack outcome)
  where
    piece p = case optionalAt "hex" p of
      Just v -> hex v
      Nothing -> do
        from <- at "from" p >>= text
        whole <- lookup from objects `onNothing` Left ("no envelope " <> unpack from)
        offset <- at "offset" p >>= integer
        size <- at "length" p >>= integer
        pure (B.take (fromInteger size) (B.drop (fromInteger offset) whole))
    segmentNamed name = case T.splitOn "/" name of
      [_, _, device, file] | [end, start, _] <- T.splitOn "-" file -> do
        bytes <- either (const Nothing) Just (hex (String device))
        (bytes,) <$> ((,) <$> readMay start <*> readMay end)
      _ -> Nothing

keyCodeVectors :: JSONObject -> Reading [TestTree]
keyCodeVectors o = do
  key <- at "key" o >>= hex
  code <- at "code" o >>= text
  accepted <- named "accepted"
  refused <- named "refused"
  pure $
    testCase "of the key" (keyCode key @?= code)
      : [testCase (unpack name) (readKeyCode c @?= Just key) | (name, c) <- ("as written", code) : accepted]
        <> [testCase (unpack name) (readKeyCode c @?= Nothing) | (name, c) <- refused]
  where
    named field =
      at field o >>= list >>= traverse (object >=> \v -> (,) <$> (at "name" v >>= text) <*> (at "code" v >>= text))

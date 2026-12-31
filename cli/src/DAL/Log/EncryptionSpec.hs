-- | The shared test vectors of the encryption of synced graphs,
-- docs/storage-sync-vectors/encryption.json, checked by an implementation of
-- docs/storage-sync-next/encryption.md, and of the statuses and the directory
-- in devices-and-the-directory.md, of its own. Nothing but these tests uses
-- it: the CLI never talks to object storage, nor reads a key. It is here so
-- that the format is known to be described well enough to be built twice, and it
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
import DAL.SQLite.Operation (bytesOf, int63, wallTime)
import Data.Aeson (Value (..))
import Data.Bits (countLeadingZeros, finiteBitSize, shiftL, shiftR, (.&.), (.|.))
import Data.ByteArray qualified as BA
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Text qualified as T
import MyPrelude hiding (at, from, keys, mapped)
import Utils.Testing hiding (elements, (.&.))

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

data Kind = SegmentKind | BlobKind | StatusKind | DirectoryKind
  deriving stock (Eq, Show, Generic)

kindByte :: Kind -> Word8
kindByte = \case
  SegmentKind -> 1
  BlobKind -> 2
  StatusKind -> 5
  DirectoryKind -> 6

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

-- | The cipher for a chunk, with the header and the object's name as the
-- associated data
chunkCipher :: Keys -> Text -> ByteString -> Word64 -> Bool -> ChaCha.State
chunkCipher keys name header i isLast = succeed do
  nonce <- ChaCha.nonce12 (bigEndian 11 i <> B.singleton (if isLast then 1 else 0))
  key <- ChaCha.key objectKey
  pure (ChaCha.finalizeAAD (ChaCha.appendAAD (header <> encodeUtf8 name) (ChaCha.initialize key nonce)))
  where
    -- the kind and the salt
    objectKey =
      authenticate keys.encryptionKey (B.cons (B.index header 4) (B.drop 21 header))
    succeed = \case
      CryptoPassed a -> a
      CryptoFailed e -> error ("a key or nonce of the wrong size: " <> show e)

seal :: Keys -> Kind -> ByteString -> Text -> ByteString -> ByteString
seal keys kind salt name content = B.concat (header : zipWith sealed [0 ..] chunks)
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
            ChaCha.encrypt chunk (chunkCipher keys name header i (fromIntegral i == length chunks - 1))
       in out <> BA.convert (ChaCha.finalize state)

inChunks :: Int -> ByteString -> [ByteString]
inChunks size bytes
  | null bytes = []
  | otherwise = let (chunk, rest) = B.splitAt size bytes in chunk : inChunks size rest

-- | The content of the object with this name, or the step of "Opening an
-- envelope" that finds it to be junk
open :: Keys -> Text -> ByteString -> Either Int ByteString
open keys name stored = do
  check 1 $
    "gso" `B.isPrefixOf` stored
      && length stored >= headerSize + 8 + authenticationSize
      && (kind `notElem` [StatusKind, DirectoryKind] || length stored <= 1024 * 1024)
  check 2 $ B.index stored 3 == 1
  check 3 $ B.index stored 4 == kindByte kind
  check 4 $ B.take 16 (B.drop 5 stored) == keys.keyId
  let (header, body) = B.splitAt headerSize stored
      sealed = inChunks (chunkSize + authenticationSize) body
      opened i chunk = do
        let (bytes, tag) = B.splitAt (length chunk - authenticationSize) chunk
            (out, state) =
              ChaCha.decrypt bytes (chunkCipher keys name header i (fromIntegral i == length sealed - 1))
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
    (SegmentKind, _) ->
      (snd <$> segmentNamed name) == Just (B.take 16 (tagOf keys kind content))
    (BlobKind, [_, _, tag]) -> tag == hexOf (tagOf keys BlobKind (contentHash content))
    (StatusKind, [_, _, device]) ->
      either (const False) (\d -> readStatus keys.graph d content /= Junk) (hex (String device))
    (DirectoryKind, _) -> readDirectory keys.graph content /= Junk
    _ -> False
  pure content
  where
    check step condition = unless condition (Left step)
    parts = T.splitOn "/" name
    kind = case parts of
      ["devices", _, "directory"] -> DirectoryKind
      "devices" : _ -> StatusKind
      "ops" : _ -> SegmentKind
      _ -> BlobKind

-- | What the name of a segment says, and its tag prefix, if it is exactly as the
-- layout has it (object-storage.md) and its positions are some that a segment has
segmentNamed :: Text -> Maybe (SegmentName, ByteString)
segmentNamed name = case T.splitOn "/" name of
  [_, _, deviceHex, file] | [end, start, tagFile] <- T.splitOn "-" file -> do
    (firstPosition, lastPosition) <- (,) <$> readMay start <*> readMay end :: Maybe (Integer, Integer)
    guard (0 < firstPosition && firstPosition <= lastPosition && lastPosition < 2 ^ (63 :: Int))
    device <- idOf deviceHex
    tag <- idOf =<< T.stripSuffix ".seg" tagFile
    let written =
          "ops/v1/" <> hexOf device <> "/" <> position lastPosition <> "-" <> position firstPosition
    guard (name == written <> "-" <> hexOf tag <> ".seg")
    pure (SegmentName device (fromInteger firstPosition) (fromInteger lastPosition), tag)
  _ -> Nothing
  where
    idOf t = either (const Nothing) Just (hex (String t)) >>= \b -> b <$ guard (length b == 16)
    position = T.justifyRight 20 '0' . tshow

-- * Statuses and the directory

-- | What a reader makes of a status or the directory
data ObjectVerdict a
  = ValidObject a
  | -- | a newer program wrote it: an upgrade is needed
    NewerObject
  | Junk
  deriving stock (Eq, Show, Generic)

data Status = Status
  { device :: ByteString,
    count :: Int64,
    lastIds :: [ByteString],
    name :: Text,
    program :: Text,
    -- | when it was retired, and by which device
    retired :: Maybe (Int64, ByteString),
    -- | the elements that this version doesn't know
    later :: [CBOR]
  }
  deriving stock (Eq, Show, Generic)

-- | Its devices, and the elements that this version doesn't know
data Directory = Directory [ByteString] [CBOR]
  deriving stock (Eq, Show, Generic)

-- | The version comes first: nothing else of an object of another version is
-- looked at. Given what reads the elements after it.
readObject :: ([CBOR] -> Either Text a) -> ByteString -> ObjectVerdict a
readObject decode content = case decodeHead content of
  Right (4, count, rest)
    | count > 0,
      Right (0, version, _) <- decodeHead rest ->
        if version /= 1
          then NewerObject
          else either (const Junk) ValidObject do
            decodeCBOR content >>= \case
              CArray (_ : elements) -> decode elements
              _ -> Left "it is not an array"
  _ -> Junk

readStatus :: ByteString -> ByteString -> ByteString -> ObjectVerdict Status
readStatus graph device = readObject \case
  g : d : count : ids : name : program : retired : later -> do
    checkGraph graph g
    unless (d == CBytes device) $ Left "it is another device's"
    Status device
      <$> int63 count
      <*> ascending ids
      <*> textOf name
      <*> textOf program
      <*> retirement retired
      <*> pure later
  _ -> Left "it has too few elements"
  where
    textOf = \case
      CText t | '\0' `notElem` t -> Right t
      _ -> Left "it is not text without U+0000"
    retirement = \case
      CNull -> Right Nothing
      CArray [wall, by] -> Just <$> ((,) <$> wallTime wall <*> bytesOf 16 by)
      _ -> Left "it is not a retirement"

readDirectory :: ByteString -> ByteString -> ObjectVerdict Directory
readDirectory graph = readObject \case
  g : devices : later -> checkGraph graph g >> (`Directory` later) <$> ascending devices
  _ -> Left "it has too few elements"

checkGraph :: ByteString -> CBOR -> Either Text ()
checkGraph graph found = unless (found == CBytes graph) $ Left "it is another graph's"

-- | Ids in order, each once
ascending :: CBOR -> Either Text [ByteString]
ascending = \case
  CArray items -> do
    ids <- traverse (bytesOf 16) items
    unless (and (zipWith (<) ids (drop 1 ids))) $ Left "they are not in order, each once"
    pure ids
  _ -> Left "it is not an array"

encodeStatus :: ByteString -> Status -> ByteString
encodeStatus graph s =
  encodeCBOR . CArray $
    [ CUInt 1,
      CBytes graph,
      CBytes s.device,
      CUInt (fromIntegral s.count),
      CArray (map CBytes s.lastIds),
      CText s.name,
      CText s.program,
      maybe CNull (\(wall, by) -> CArray [signed wall, CBytes by]) s.retired
    ]
      <> s.later
  where
    signed n
      | n < 0 = CNegative (fromIntegral (-1 - n))
      | otherwise = CUInt (fromIntegral n)

encodeDirectory :: ByteString -> Directory -> ByteString
encodeDirectory graph (Directory devices later) =
  encodeCBOR . CArray $ [CUInt 1, CBytes graph, CArray (map CBytes devices)] <> later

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
  let spelled = T.filter (\c -> c /= '-' && not (isWhiteSpace c)) code
  -- (the lower case of some other letters is ASCII)
  guard (all (< '\x80') spelled)
  digits <- T.stripPrefix "gk1" (T.map mapped (toLower spelled))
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

-- | Whether the character has the property White_Space of Unicode (which
-- 'isSpace' and the general category don't say)
isWhiteSpace :: Char -> Bool
isWhiteSpace c =
  (c >= '\t' && c <= '\r')
    || (c >= '\x2000' && c <= '\x200a')
    || c `elem` (" \x85\xa0\x1680\x2028\x2029\x202f\x205f\x3000" :: String)

-- * The vectors

-- | The segments of docs/storage-sync-vectors/operations.json, sealed
test_segmentEnvelopes :: IO TestTree
test_segmentEnvelopes = do
  let vectorsFile = "../docs/storage-sync-vectors/operations.json"
  json <- readFile vectorsFile
  either (fail . ((vectorsFile <> ": ") <>)) pure do
    vectors <- eitherDecodeStrict json >>= object
    graphObject <- at "graph" vectors >>= object
    keys <- derivedFrom <$> (at "id" graphObject >>= hex) <*> (at "key" graphObject >>= hex)
    segments <- at "segments" vectors >>= list >>= traverse object
    valid <- filterM (fmap (== "valid") . (at "outcome" >=> text)) segments
    sealed <- for valid \o -> do
      name <- at "name" o >>= text
      (content, checkContent) <- vectorBytes o
      envelope <- at "envelope" o >>= object
      salt <- at "salt" envelope >>= hex
      objectName <- at "objectName" o >>= text
      expected <- (,) <$> (at "length" envelope >>= integer) <*> (at "sha256" envelope >>= hex)
      pure $ testCase (unpack name) do
        checkContent
        let bytes = seal keys SegmentKind salt objectName (toStrict content)
        (toInteger (length bytes), contentHash bytes) @?= expected
    pure $
      testGroup
        "envelopes of the segments"
        (testCase "of each valid one" (length sealed @?= 14) : sealed)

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
    segmentNames <- at "segmentNames" names >>= list >>= traverse (object >=> segmentName)
    statuses <-
      at "statuses" vectors >>= list >>= traverse \v -> do
        o <- object v
        device <- at "device" o >>= hex
        objectVector (readStatus keys.graph device) (encodeStatus keys.graph) "status" status o
    directories <-
      at "directories" vectors >>= list >>= traverse \v ->
        object v >>= objectVector (readDirectory keys.graph) (encodeDirectory keys.graph) "directory" directory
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
          testGroup "names of segments" (segmentNames <> [otherNames]),
          testGroup "statuses" (statuses <> [newerStatus keys]),
          testGroup "directories" directories,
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
  find ((== number) . toInteger . kindByte) [SegmentKind, BlobKind, StatusKind, DirectoryKind]
    `onNothing` Left ("an unknown kind: " <> show number)

-- | The name of the vector, its envelope as sealed here, and its test
sealedVector :: Keys -> JSONObject -> Reading (Text, ByteString, Assertion)
sealedVector keys o = do
  name <- at "name" o >>= text
  kind <- at "kind" o >>= kindNumbered
  salt <- at "salt" o >>= hex
  objectName <- at "objectName" o >>= text
  given <- at "content" o >>= object
  (content, checkContent) <- contentIn given
  size <- at "length" o >>= integer
  digest <- at "sha256" o >>= hex
  whole <- traverse hex (optionalAt "envelope" o)
  let envelope = seal keys kind salt objectName content
  pure . (name,envelope,) $ do
    checkContent
    (toInteger (length envelope), contentHash envelope) @?= (size, digest)
    for_ whole (envelope @?=)
    (open keys objectName envelope == Right content) @? "it doesn't open to its content"

-- | What an envelope seals, and a check of its length and hash if it is given
-- in pieces
contentIn :: JSONObject -> Reading (ByteString, Assertion)
contentIn given
  | Just v <- optionalAt "hex" given = (,pure ()) <$> hex v
  | Just v <- optionalAt "patternLength" given = (,pure ()) . patternOf <$> int64 v
  | otherwise = first toStrict <$> vectorBytes given

refusedVector :: Keys -> Map Text ByteString -> JSONObject -> Reading TestTree
refusedVector keys objects o = do
  name <- at "name" o >>= text
  objectName <- at "objectName" o >>= text
  outcome <- at "outcome" o >>= text
  (bytes, checks) <- unzip <$> (at "pieces" o >>= list >>= traverse (object >=> piece))
  let opened = open keys objectName (B.concat bytes)
  testCase (unpack name) . (sequence_ checks >>) <$> case outcome of
    "junk" -> do
      step <- at "step" o >>= integer
      pure (either (Just . toInteger) (const Nothing) opened @?= Just step)
    -- only the directory has this outcome: the engine stops there
    "another-key" -> do
      step <- at "step" o >>= integer
      pure do
        objectName @?= "devices/v1/directory"
        either (Just . toInteger) (const Nothing) opened @?= Just step
    "invalid-segment" -> do
      (segment, _) <- segmentNamed objectName `onNothing` Left "not the name of a segment"
      pure case readSegment keys.graph segment . L.fromStrict <$> opened of
        Right (InvalidSegment _) -> pure ()
        other -> assertFailure ("expected an invalid segment, got " <> show other)
    _ -> Left ("an unknown outcome: " <> unpack outcome)
  where
    piece p
      | Just v <- optionalAt "hex" p = (,pure ()) <$> hex v
      | Just v <- optionalAt "sealed" p = do
          given <- object v
          kind <- at "kind" given >>= kindNumbered
          salt <- at "salt" given >>= hex
          sealedFor <- at "objectName" given >>= text
          (content, checkContent) <- at "content" given >>= object >>= contentIn
          size <- at "length" given >>= integer
          digest <- at "sha256" given >>= hex
          let sealed = seal keys kind salt sealedFor content
          pure . (sealed,) $ do
            checkContent
            (toInteger (length sealed), contentHash sealed) @?= (size, digest)
      | otherwise = do
          from <- at "from" p >>= text
          whole <- lookup from objects `onNothing` Left ("no envelope " <> unpack from)
          offset <- at "offset" p >>= integer
          size <- at "length" p >>= integer
          pure (B.take (fromInteger size) (B.drop (fromInteger offset) whole), pure ())

-- | Names under @ops/v1/@ of another shape than a segment's
otherNames :: TestTree
otherNames = testCase "of another shape" do
  let name device end start tag suffix =
        "ops/v1/" <> device <> "/" <> end <> "-" <> start <> "-" <> tag <> suffix
      hexDigits = T.replicate 16 "ab"
      one = T.replicate 19 "0" <> "1"
  segmentNamed (name hexDigits one one hexDigits ".seg") @?= Just (SegmentName (B.replicate 16 0xab) 1 1, B.replicate 16 0xab)
  for_
    [ name (toUpper hexDigits) one one hexDigits ".seg",
      name hexDigits one one (toUpper hexDigits) ".seg",
      name hexDigits "1" one hexDigits ".seg",
      name hexDigits one ("0" <> one) hexDigits ".seg",
      name hexDigits one ("+" <> T.drop 1 one) hexDigits ".seg",
      name (T.drop 2 hexDigits) one one hexDigits ".seg",
      name hexDigits one one (T.drop 2 hexDigits) ".seg",
      name hexDigits one one hexDigits "",
      name hexDigits one one hexDigits ".snap",
      "ops/v1/" <> hexDigits
    ]
    \n -> (n, segmentNamed n) @?= (n, Nothing)

-- | The version comes before everything after it, but must be written shortest
newerStatus :: Keys -> TestTree
newerStatus keys = testCase "only the version of a newer one is read" do
  let verdictOn = readStatus keys.graph (B.replicate 16 1)
  verdictOn "\x82\x02\xff" @?= NewerObject
  verdictOn "\x82\x1b\xff\xff\xff\xff\xff\xff\xff\xff" @?= NewerObject
  for_ ["\x82\x18\x02\xff", "\x98\x02\x02\xff", "\x9f\x02\xff", "\x80", "\x82\x20\x00", "\x82\x01\xff", ""] \bytes ->
    (bytes, verdictOn bytes) @?= (bytes, Junk)

segmentName :: JSONObject -> Reading TestTree
segmentName o = do
  name <- at "name" o >>= text
  found <- segmentNamed <$> (at "objectName" o >>= text)
  testCase (unpack name)
    <$> ( at "outcome" o >>= text >>= \case
            "valid" -> do
              segment <-
                SegmentName
                  <$> (at "device" o >>= hex)
                  <*> (at "first" o >>= int64)
                  <*> (at "last" o >>= int64)
              tag <- at "tagPrefix" o >>= hex
              pure (found @?= Just (segment, tag))
            "invalid" -> pure (found @?= Nothing)
            outcome -> Left ("an unknown outcome: " <> unpack outcome)
        )

-- | The test of a status or a directory, given what reads and writes one, and
-- the field with its structured form and what reads that
objectVector ::
  (Eq a, Show a) =>
  (ByteString -> ObjectVerdict a) ->
  (a -> ByteString) ->
  Text ->
  (JSONObject -> Reading a) ->
  JSONObject ->
  Reading TestTree
objectVector readBytes encoded field structured o = do
  name <- at "name" o >>= text
  (bytes, checkBytes) <- first toStrict <$> vectorBytes o
  testCase (unpack name) . (checkBytes >>)
    <$> ( at "outcome" o >>= text >>= \case
            "valid" -> do
              expected <- at field o >>= object >>= structured
              pure do
                readBytes bytes @?= ValidObject expected
                encoded expected @?= bytes
            "invalid" -> pure (readBytes bytes @?= Junk)
            "newer-version" -> pure (readBytes bytes @?= NewerObject)
            outcome -> Left ("an unknown outcome: " <> unpack outcome)
        )

status :: JSONObject -> Reading Status
status o =
  Status
    <$> (at "device" o >>= hex)
    <*> (at "count" o >>= int64)
    <*> case optionalAt "lastIdsBelow" o of
      Just v -> (\below -> map (bigEndian 16) [0 .. fromInteger below - 1]) <$> integer v
      Nothing -> at "lastIds" o >>= list >>= traverse hex
    <*> (at "name" o >>= text)
    <*> (at "program" o >>= text)
    <*> ( at "retired" o >>= \case
            Null -> Right Nothing
            v ->
              list v >>= \case
                [wall, by] -> Just <$> ((,) <$> int64 wall <*> hex by)
                other -> Left ("not a retirement: " <> show other)
        )
    <*> laterElements o

directory :: JSONObject -> Reading Directory
directory o = Directory <$> (at "devices" o >>= list >>= traverse hex) <*> laterElements o

laterElements :: JSONObject -> Reading [CBOR]
laterElements = at "later" >=> list >=> traverse (hex >=> first unpack . decodeCBOR)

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

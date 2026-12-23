-- | The shared test vectors of the design to build,
-- docs/storage-sync-vectors/operations.json: the CLI must encode and decode
-- operations and segments byte for byte as GraphKit does.
module DAL.Log.VectorsSpec where

import DAL.Log.Items
import DAL.Log.Labels (toNFC)
import DAL.Log.Operation
import DAL.Log.Segment
import DAL.SQLite.CBOR (decodeCBOR, encodeCBOR)
import DAL.SQLite.Operation (Hlc (..), Tag (..), nextHlc)
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString.Lazy qualified as L
import Data.Char (chr, ord)
import Models.Edge
import Models.NID
import MyPrelude hiding (at, bool)
import Numeric (readHex, showHex)
import Utils.Testing

-- | Every vector, as a test
test_logVectors :: IO TestTree
test_logVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/operations.json"
      named o = testCase (either (const "?") unpack (at "name" o >>= text))
      group vectors name toTest = do
        found <- at (pack name) vectors >>= list >>= traverse object
        pure $ testGroup name [named o (either assertFailure id (toTest o)) | o <- found]
  readFile vectorsFile
    >>= either (fail . ((vectorsFile <> ": ") <>)) pure . \json -> do
      vectors <- eitherDecodeStrict json >>= object
      graph <- at "graph" vectors >>= object >>= at "id" >>= hex
      cap <- at "itemCap" vectors >>= integer
      testGroup "log vectors"
        <$> sequence
          [ pure (testCase "item cap" (toInteger itemCap @?= cap)),
            group vectors "operations" operationVector,
            group vectors "segments" (segmentVector graph)
          ]

-- | The deterministic CBOR and the clock,
-- docs/storage-sync-vectors/cbor-and-clocks.json. The CLI receives no
-- operations, so it has no rule for receiving a clock.
test_cborAndClockVectors :: IO TestTree
test_cborAndClockVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/cbor-and-clocks.json"
      name o = either (const "?") unpack (at "name" o >>= text)
      group vectors key toTest = do
        found <- at key vectors >>= list >>= traverse object
        pure $
          testGroup
            (unpack key)
            [testCase (name o) (either assertFailure id t) | o <- found, Just t <- [toTest o]]
      isLocal o = (at "event" o >>= text) == Right "local"
  readFile vectorsFile
    >>= either (fail . ((vectorsFile <> ": ") <>)) pure . \json -> do
      vectors <- eitherDecodeStrict json >>= object
      testGroup "CBOR and clock vectors"
        <$> sequence
          [ group vectors "wellFormedCBOR" \o -> Just do
              bytes <- at "cbor" o >>= hex
              pure $ (encodeCBOR <$> decodeCBOR bytes) @?= Right bytes,
            group vectors "invalidCBOR" \o -> Just do
              bytes <- at "cbor" o >>= hex
              pure $ isLeft (decodeCBOR bytes) @? "decoded",
            group vectors "hlc" \o ->
              if isLocal o
                then Just do
                  state <- at "state" o >>= clock
                  now <- at "now" o >>= integer
                  expected <- at "result" o >>= clock
                  pure $ nextHlc (fromInteger now) state @?= expected
                else Nothing
          ]

type JSONObject = KeyMap Value

operationVector :: JSONObject -> Reading Assertion
operationVector o = do
  (bytes, checkBytes) <- vectorBytes o
  outcome <- at "outcome" o >>= text
  let verdict = checkOperation bytes
      identified = (,) <$> (at "device" o >>= hex) <*> (at "seq" o >>= int64)
      unexpected = assertFailure ("expected " <> unpack outcome <> ", got " <> show verdict)
  (checkBytes >>) <$> case (outcome, optionalAt "operation" o) of
    ("valid", Just structured) -> do
      op <- operation structured
      pure do
        decodeOperation bytes
          @?= ( Valid
                  Header
                    { device = op.device,
                      seqNumber = op.seqNumber,
                      hlc = op.hlc,
                      isImport = op.isImport,
                      actionCount = length op.actions
                    },
                Just op
              )
        encodeOperation op @?= Right bytes
    ("waits", _) -> do
      expected <- identified
      version <- at "version" o >>= integer
      pure do
        verdictId verdict @?= Just expected
        case verdict of
          Waits _ _ (UnknownVersion v) -> toInteger v @?= version
          Waits {} -> version @?= 1
          _ -> unexpected
    ("invalid", _) -> do
      expected <- identified
      pure case verdict of
        Invalid device seqNumber _ -> (device, seqNumber) @?= expected
        _ -> unexpected
    ("no-identity", _) -> pure case verdict of
      NoIdentity _ -> pure ()
      _ -> unexpected
    _ -> Left ("an unknown outcome: " <> unpack outcome)

segmentVector :: ByteString -> JSONObject -> Reading Assertion
segmentVector graph o = do
  (bytes, checkBytes) <- vectorBytes o
  outcome <- at "outcome" o >>= text
  device <- at "device" o >>= hex
  start <- at "seqStart" o >>= integer
  end <- at "seqEnd" o >>= integer
  let verdict = readSegment graph device (fromInteger start, fromInteger end) bytes
      unexpected = assertFailure ("expected " <> unpack outcome <> ", got " <> show verdict)
  (checkBytes >>) <$> case outcome of
    "valid" -> do
      expected <-
        at "operations" o >>= list >>= traverse \v -> do
          op <- object v
          (,) <$> (at "length" op >>= int64) <*> (at "sha256" op >>= hex)
      pure case verdict of
        ValidSegment operations -> do
          [(L.length op, contentHash (toStrict op)) | (_, op) <- operations] @?= expected
          encodeSegment graph device (fromInteger start) (map snd operations) @?= bytes
        _ -> unexpected
    "invalid" -> pure case verdict of
      InvalidSegment _ -> pure ()
      _ -> unexpected
    "newer-version" -> pure case verdict of
      NewerSegment _ -> pure ()
      _ -> unexpected
    _ -> Left ("an unknown outcome: " <> unpack outcome)

-- | The normalization of label texts, docs/storage-sync-vectors/label-texts.json
test_labelTextVectors :: IO TestTree
test_labelTextVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/label-texts.json"
      points :: Text -> Text
      points = unwords . map (\c -> pack (showHex (ord c) "")) . unpack
      check o = do
        name <- at "name" o >>= text
        input <- at "text" o >>= text
        nfc <- at "nfc" o >>= text
        characters <- for (words input) \point -> case readHex (unpack point) of
          [(n, "")] -> Right (chr n)
          _ -> Left ("not a code point: " <> unpack point)
        pure $ testCase (unpack name) do
          let normalized = toNFC (pack characters)
          points normalized @?= nfc
          points (toNFC normalized) @?= nfc
  readFile vectorsFile
    >>= either (fail . ((vectorsFile <> ": ") <>)) (pure . testGroup "label text vectors")
      . \json ->
        eitherDecodeStrict json >>= object >>= at "normalization" >>= list >>= traverse (object >=> check)

-- * Reading the vectors

-- | The bytes of a vector, and a check of their length and hash if they are
-- given in pieces
vectorBytes :: JSONObject -> Reading (LByteString, Assertion)
vectorBytes o = case optionalAt "cbor" o of
  Just v -> (,pure ()) . L.fromStrict <$> hex v
  Nothing -> do
    bytes <- mconcat <$> (at "pieces" o >>= list >>= traverse (object >=> piece))
    size <- at "length" o >>= int64
    digest <- at "sha256" o >>= hex
    -- in one chunk: millions of small ones make every garbage collection slow
    pure (L.fromStrict (toStrict bytes), (L.length bytes, contentHash (toStrict bytes)) @?= (size, digest))
  where
    piece p
      | Just v <- optionalAt "hex" p = L.fromStrict <$> hex v
      | Just v <- optionalAt "patternLength" p = L.fromStrict . patternOf <$> int64 v
      | otherwise = do
          unit <- at "repeat" p >>= hex
          count <- at "count" p >>= int64
          pure (L.take (fromIntegral (length unit) * count) (L.cycle (L.fromStrict unit)))

-- | Bytes of which byte i is i mod 251
patternOf :: Int64 -> ByteString
patternOf size = toStrict (L.take size (L.cycle (L.pack [0 .. 250])))

operation :: Value -> Reading Operation
operation v = do
  o <- object v
  device <- at "device" o >>= hex
  seqNumber <- at "seq" o >>= int64
  hlc <- Hlc <$> (at "wall" o >>= int64) <*> (at "counter" o >>= int64)
  isImport <- at "import" o >>= bool
  actions <- at "actions" o >>= list >>= traverse (object >=> action)
  pure Operation {..}

action :: JSONObject -> Reading Action
action o =
  at "kind" o >>= integer >>= \case
    1 -> AddEdge <$> edge
    2 -> RemoveEdge <$> edge <*> tags "removed"
    3 ->
      AddNode
        <$> nid "node"
        <*> traverse clock (optionalAt "created" o)
        <*> traverse int64 (optionalAt "fileModified" o)
    4 -> RemoveNode <$> nid "node" <*> tags "removed"
    5 -> SetData <$> nid "node" <*> content <*> tags "replaces"
    kind -> Left ("an unknown kind: " <> show kind)
  where
    nid key = unsafeNID <$> (at key o >>= text)
    edge = Edge <$> nid "source" <*> nid "label" <*> nid "sink"
    tags key = at key o >>= list >>= traverse tag
    tag =
      list >=> \case
        [d, s, i] -> Tag <$> hex d <*> int64 s <*> int64 i
        other -> Left ("not a tag: " <> show other)
    content =
      at "hash" o >>= \case
        Null -> Right Deleted
        digest -> Content <$> hex digest <*> (at "size" o >>= int64) <*> inline
    inline = case (optionalAt "inline" o, optionalAt "inlinePatternLength" o) of
      (Just v, _) -> Just <$> hex v
      (_, Just v) -> Just . patternOf <$> int64 v
      _ -> Right Nothing

-- * Reading JSON

type Reading = Either String

object :: Value -> Reading (KeyMap.KeyMap Value)
object = \case
  Object o -> Right o
  other -> Left ("not an object: " <> show other)

at :: Text -> KeyMap.KeyMap Value -> Reading Value
at key o = KeyMap.lookup (Key.fromText key) o `onNothing` Left ("no " <> unpack key)

optionalAt :: Text -> KeyMap.KeyMap Value -> Maybe Value
optionalAt key = KeyMap.lookup (Key.fromText key)

list :: Value -> Reading [Value]
list = \case
  Array a -> Right (toList a)
  other -> Left ("not an array: " <> show other)

text :: Value -> Reading Text
text = \case
  String t -> Right t
  other -> Left ("not a string: " <> show other)

bool :: Value -> Reading Bool
bool = \case
  Bool b -> Right b
  other -> Left ("not a boolean: " <> show other)

-- | An integer, read exactly
integer :: Value -> Reading Integer
integer = \case
  Number n
    | (i, 0) <- properFraction n -> Right i
  other -> Left ("not an integer: " <> show other)

int64 :: Value -> Reading Int64
int64 v = do
  i <- integer v
  unless (toInteger (fromInteger i :: Int64) == i) $
    Left ("an integer that doesn't fit 64 bits: " <> show i)
  pure (fromInteger i)

hex :: Value -> Reading ByteString
hex = text >=> convertFromBase Base16 . encodeUtf8

clock :: Value -> Reading Hlc
clock =
  list >=> \case
    [wall, counter] -> Hlc <$> int64 wall <*> int64 counter
    other -> Left ("not a clock: " <> show other)

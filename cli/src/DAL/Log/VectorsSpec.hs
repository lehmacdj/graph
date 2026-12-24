-- | The shared test vectors of the design to build, in
-- docs/storage-sync-vectors: the CLI must encode, decode and name operations,
-- and read segments, exactly as GraphKit does.
module DAL.Log.VectorsSpec where

import DAL.Log.Items
import DAL.Log.Labels (toNFC)
import DAL.Log.Operation
import DAL.Log.Segment
import DAL.SQLite.CBOR (decodeCBOR, encodeCBOR)
import DAL.SQLite.Operation (Hlc (..), nextHlc)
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

-- | Operations and segments, docs/storage-sync-vectors/operations.json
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

spec_newerSegment :: Spec
spec_newerSegment = do
  let verdictOn = readSegment (replicate 16 1) (SegmentName (replicate 16 2) 1 1)
  it "reads only the version of a segment of another version" do
    verdictOn "\x82\x02\xff" `shouldBe` NewerSegment 2
    verdictOn "\x81\x00" `shouldBe` NewerSegment 0
    verdictOn "\x82\x1b\xff\xff\xff\xff\xff\xff\xff\xff" `shouldBe` NewerSegment maxBound
  it "takes a version only in its shortest form, in an array of a definite length" $
    for_ ["\x82\x18\x02\xff", "\x98\x02\x02\xff", "\x9f\x02\xff", "\x80", "\x82\x20\x00", ""] \bytes ->
      verdictOn bytes `shouldSatisfy` \case InvalidSegment _ -> True; _ -> False

-- | The ids of changes, docs/storage-sync-vectors/change-ids.json
test_changeIdVectors :: IO TestTree
test_changeIdVectors = do
  let vectorsFile = "../docs/storage-sync-vectors/change-ids.json"
      group vectors key toTest = do
        found <- at key vectors >>= list >>= traverse object
        testGroup (unpack key) <$> for found \o ->
          testCase <$> (unpack <$> (at "name" o >>= text)) <*> (at "change" o >>= hex >>= toTest o)
      idOf = verdictId . checkOperation
  readFile vectorsFile
    >>= either (fail . ((vectorsFile <> ": ") <>)) pure . \json -> do
      vectors <- eitherDecodeStrict json >>= object
      testGroup "change id vectors"
        <$> sequence
          [ group vectors "changeIds" \o change -> do
              expected <- at "id" o >>= hex
              pure do
                idOf (L.fromStrict change) @?= Just expected
                -- also where the bytes come in chunks
                idOf (L.fromChunks (map singleton (unpack change))) @?= Just expected
                -- and as a writer computes it
                for_ (snd (decodeOperation (L.fromStrict change))) \op ->
                  encodeOperation op @?= Right (expected, L.fromStrict change),
            group vectors "noId" \_ change ->
              pure $ idOf (L.fromStrict change) @?= Nothing,
            do
              segment <- at "changesOfASegment" vectors >>= object
              items <- at "items" segment >>= hex
              ids <- at "ids" segment >>= list >>= traverse optionalHex
              let device = replicate 16 1
                  graph = replicate 16 2
                  name = SegmentName device 1 1
                  -- the same segment with these changes
                  bytes = L.dropEnd 1 (encodeSegment graph name [] []) <> L.fromStrict items
              pure . testCase "changesOfASegment" $ case readSegment graph name bytes of
                ValidSegment [] changes -> map (verdictId . fst) changes @?= ids
                other -> assertFailure (show other)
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
                  pure $ nextHlc (fromInteger now) state @?= Just expected
                else Nothing
          ]

type JSONObject = KeyMap Value

operationVector :: JSONObject -> Reading Assertion
operationVector o = do
  (bytes, checkBytes) <- vectorBytes o
  outcome <- at "outcome" o >>= text
  name <- traverse hex (optionalAt "id" o)
  let verdict = checkOperation bytes
      unexpected = assertFailure ("expected " <> unpack outcome <> ", got " <> show verdict)
  ((checkBytes >> (verdictId verdict @?= name)) >>) <$> case (outcome, optionalAt "operation" o) of
    ("valid", Just structured) -> do
      op <- operation structured
      pure do
        snd (decodeOperation bytes) @?= Just op
        second Just <$> (swap <$> encodeOperation op) @?= Right (bytes, name)
    ("waits", _) -> do
      version <- at "version" o >>= integer
      pure case verdict of
        Waits _ (UnknownVersion v) -> toInteger v @?= version
        Waits {} -> version @?= 1
        _ -> unexpected
    ("invalid", _) -> pure case verdict of
      Invalid _ _ -> pure ()
      _ -> unexpected
    ("no-id", _) -> pure case verdict of
      NoId _ -> pure ()
      _ -> unexpected
    _ -> Left ("an unknown outcome: " <> unpack outcome)

segmentVector :: ByteString -> JSONObject -> Reading Assertion
segmentVector graph o = do
  (bytes, checkBytes) <- vectorBytes o
  outcome <- at "outcome" o >>= text
  name <-
    SegmentName <$> (at "device" o >>= hex) <*> (at "first" o >>= int64) <*> (at "last" o >>= int64)
  let verdict = readSegment graph name bytes
      unexpected = assertFailure ("expected " <> unpack outcome <> ", got " <> show verdict)
  (checkBytes >>) <$> case outcome of
    "valid" -> do
      held <-
        at "lists" o >>= list >>= traverse \v ->
          list v >>= \case
            [start, end, tag] -> HeldSegment <$> int64 start <*> int64 end <*> hex tag
            other -> Left ("not a segment: " <> show other)
      expected <-
        at "operations" o >>= list >>= traverse \v -> do
          op <- object v
          (,,) <$> (at "length" op >>= int64) <*> (at "sha256" op >>= hex) <*> (at "id" op >>= optionalHex)
      pure case verdict of
        ValidSegment held' operations -> do
          held' @?= held
          [(L.length op, contentHash (toStrict op), verdictId v) | (v, op) <- operations] @?= expected
          encodeSegment graph name held (map snd operations) @?= bytes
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
  previous <- at "previous" o >>= optionalHex
  random <- at "random" o >>= hex
  hlc <- Hlc <$> (at "wall" o >>= int64) <*> (at "counter" o >>= int64)
  isImport <- at "import" o >>= bool
  actions <- at "actions" o >>= list >>= traverse (object >=> action)
  pure Operation {..}

action :: JSONObject -> Reading (Action LogTag)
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
    tag = \case
      Array a | [change, i] <- toList a -> TagOf <$> hex change <*> int64 i
      i -> OwnTag <$> int64 i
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

optionalHex :: Value -> Reading (Maybe ByteString)
optionalHex = \case
  Null -> Right Nothing
  v -> Just <$> hex v

clock :: Value -> Reading Hlc
clock =
  list >=> \case
    [wall, counter] -> Hlc <$> int64 wall <*> int64 counter
    other -> Left ("not a clock: " <> show other)

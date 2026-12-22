-- | The shared test vectors of the design to build,
-- docs/storage-sync-vectors/operations.json: the CLI must encode and decode
-- operations and segments byte for byte as GraphKit does.
module DAL.Log.VectorsSpec where

import DAL.Log.Items
import DAL.Log.Operation
import DAL.Log.Segment
import DAL.SQLite.Operation (Hlc (..), Tag (..))
import DAL.SQLite.OperationSpec
  ( Reading,
    at,
    bool,
    clock,
    hex,
    int64,
    integer,
    list,
    object,
    optionalAt,
    text,
  )
import Data.Aeson (Value (..))
import Data.Aeson.KeyMap (KeyMap)
import Data.ByteString.Lazy qualified as L
import Models.Edge
import Models.NID
import MyPrelude hiding (at, bool)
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
    3 -> AddNode <$> nid "node" <*> traverse clock (optionalAt "created" o)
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

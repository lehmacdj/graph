-- | The shared test vectors of docs/storage-sync-vectors/: the CLI must
-- encode and decode operations byte for byte as every other implementation
-- does, and agree on which bytes are not operations.
module DAL.SQLite.OperationSpec where

import DAL.SQLite.Blobs
import DAL.SQLite.CBOR
import DAL.SQLite.Operation
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Models.Edge
import Models.NID
import MyPrelude hiding (at, bool)
import Utils.Testing

vectorsFile :: FilePath
vectorsFile = "../docs/storage-sync-vectors/vectors.json"

-- | Every vector, as a test
test_vectors :: IO TestTree
test_vectors = do
  vectors <-
    readFile vectorsFile
      >>= either (fail . ("can't read " <>) . (vectorsFile <>) . (": " <>)) pure
        . (eitherDecodeStrict >=> object)
  let vectorGroup name = vectorGroupOf name (const True)
      -- of the vectors of the group, those that the predicate keeps
      vectorGroupOf name keep toTest =
        testGroup name . either (pure . failing) (map toTest . filter keep) $
          at (pack name) vectors >>= list
      failing e = testCase "reading the vectors" (assertFailure e)
      named value run =
        testCase (either (const "?") unpack (object value >>= at "name" >>= text)) $
          either assertFailure id run
  pure $
    testGroup
      "vectors"
      [ vectorGroup "operations" \v -> named v do
          o <- object v
          op <- at "operation" o >>= operation
          bytes <- at "cbor" o >>= hex
          isFullyDecoded <- at "fullyDecoded" o >>= bool
          pure do
            encodeOperation op @?= bytes
            decodeOperation bytes @?= Version1 op
            fullyDecoded op @?= isFullyDecoded,
        vectorGroup "unknownVersionOperations" \v -> named v do
          o <- object v
          version <- at "version" o >>= integer
          device <- at "device" o >>= hex
          seqNumber <- at "seq" o >>= integer
          bytes <- at "cbor" o >>= hex
          pure $
            decodeOperation bytes
              @?= OtherVersion (fromInteger version) device (fromInteger seqNumber),
        vectorGroup "invalidCBOR" \v -> named v do
          bytes <- object v >>= at "cbor" >>= hex
          pure do
            isLeft (decodeCBOR bytes) @? "decoded"
            isInvalid (decodeOperation bytes) @? "decoded as an operation",
        vectorGroup "wellFormedCBOR" \v -> named v do
          bytes <- object v >>= at "cbor" >>= hex
          pure do
            fmap encodeCBOR (decodeCBOR bytes) @?= Right bytes
            isInvalid (decodeOperation bytes) @? "decoded as an operation",
        vectorGroup "invalidOperations" \v -> named v do
          bytes <- object v >>= at "cbor" >>= hex
          pure do
            isRight (decodeCBOR bytes) @? "not CBOR"
            isInvalid (decodeOperation bytes) @? show (decodeOperation bytes),
        vectorGroup "segments" \v -> named v do
          o <- object v
          segment <- at "segment" o >>= object
          version <- at "version" segment >>= integer
          graph <- at "graph" segment >>= hex
          device <- at "device" segment >>= hex
          start <- at "seqStart" segment >>= integer
          end <- at "seqEnd" segment >>= integer
          ops <- at "operations" segment >>= list >>= traverse hex
          bytes <- at "cbor" o >>= hex
          pure do
            encodeCBOR
              ( CArray
                  [ CUInt (fromInteger version),
                    CBytes graph,
                    CBytes device,
                    CUInt (fromInteger start),
                    CUInt (fromInteger end),
                    CArray (map CBytes ops)
                  ]
              )
              @?= bytes
            for_ ops \op ->
              case decodeOperation op of
                Version1 _ -> pure ()
                other -> assertFailure ("an operation of the segment: " <> show other),
        vectorGroup "blobs" \v -> named v do
          o <- object v
          content <- at "content" o >>= hex
          digest <- at "hash" o >>= hex
          path <- at "path" o >>= text
          pure do
            blobHash content @?= digest
            blobPath "." digest @?= "." </> unpack path,
        -- receiving is the sync engine's, which the CLI doesn't run
        -- the local events only: the CLI receives no operations (the sync
        -- engine applies those of other devices), so it has no receive rule
        vectorGroupOf "hlc" isLocalEvent \v -> named v do
          o <- object v
          state <- at "state" o >>= clock
          now <- at "now" o >>= integer
          expected <- at "result" o >>= clock
          pure $ nextHlc (fromInteger now) state @?= expected
      ]
  where
    isLocalEvent v = (object v >>= at "event" >>= text) == Right "local"
    isInvalid = \case
      Invalid _ -> True
      _ -> False

-- * Reading the structured form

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
  unless (i >= 0 && i <= toInteger (maxBound :: Int64)) $
    Left ("an integer outside of 0 to 2^63 - 1: " <> show i)
  pure (fromInteger i)

hex :: Value -> Reading ByteString
hex = text >=> convertFromBase Base16 . encodeUtf8

clock :: Value -> Reading Hlc
clock =
  list >=> \case
    [wall, counter] -> Hlc <$> int64 wall <*> int64 counter
    other -> Left ("not a clock: " <> show other)

operation :: Value -> Reading Operation
operation v = do
  o <- object v
  device <- at "device" o >>= hex
  seqNumber <- at "seq" o >>= int64
  hlc <- Hlc <$> (at "wall" o >>= int64) <*> (at "counter" o >>= int64)
  actions <- at "actions" o >>= list >>= traverse action
  unknownKeys <- extra o
  pure Operation {device, seqNumber, hlc, actions, unknownKeys}

action :: Value -> Reading OperationAction
action v = do
  o <- object v
  kind <- at "kind" o >>= integer
  unknown <- extra o
  let nid = fmap unsafeNID . text
      anEdge =
        Edge
          <$> (at "source" o >>= nid)
          <*> (at "label" o >>= text)
          <*> (at "sink" o >>= nid)
      removed = at "removed" o >>= list >>= traverse tag
      known = fmap (`KnownAction` unknown)
  case kind of
    1 -> known (AddEdge <$> anEdge)
    2 -> known (RemoveEdge <$> anEdge <*> removed)
    3 -> known (AddNode <$> (at "node" o >>= nid))
    4 -> known (RemoveNode <$> (at "node" o >>= nid) <*> removed)
    5 -> known do
      n <- at "node" o >>= nid
      SetData n <$> case at "hash" o of
        Right Null -> Right Nothing
        given -> do
          digest <- given >>= hex
          size <- at "size" o >>= int64
          pure (Just (digest, size))
    _ -> Right (UnknownAction (fromInteger kind) unknown)
  where
    tag =
      list >=> \case
        [d, s, i] -> Tag <$> hex d <*> int64 s <*> int64 i
        other -> Left ("not a tag: " <> show other)

-- | The map keys that the format doesn't define, in @extra@
extra :: KeyMap.KeyMap Value -> Reading (Map CBOR CBOR)
extra o = case optionalAt "extra" o of
  Nothing -> Right mempty
  Just v -> mapFromList <$> (list v >>= traverse entry)

-- | A key (a number for an unsigned integer, and otherwise tagged) and a
-- value
entry :: Value -> Reading (CBOR, CBOR)
entry =
  list >=> \case
    [k@(Number _), value] -> (,) <$> (CUInt . fromInteger <$> integer k) <*> tagged value
    [k, value] -> (,) <$> tagged k <*> tagged value
    other -> Left ("not a map entry: " <> show other)

-- | A value in the tagged JSON form of CBOR
tagged :: Value -> Reading CBOR
tagged = \case
  Null -> Right CNull
  Object o
    | Just t <- optionalAt "tag" o -> CTag . fromInteger <$> integer t <*> (at "value" o >>= tagged)
    | otherwise -> case KeyMap.toList o of
        [(key, value)] -> case Key.toText key of
          "uint" -> CUInt . fromInteger <$> integer value
          "negative" -> CNegative . fromInteger <$> integer value
          "bytes" -> CBytes <$> hex value
          "text" -> CText <$> text value
          "array" -> CArray <$> (list value >>= traverse tagged)
          "map" -> CMap . mapFromList <$> (list value >>= traverse entry)
          "simple" -> CSimple . fromInteger <$> integer value
          "float16" -> CFloat16 . fromBytes <$> hex value
          "float32" -> CFloat32 . fromBytes <$> hex value
          "float64" -> CFloat64 . fromBytes <$> hex value
          other -> Left ("an unknown tagged value " <> unpack other)
        _ -> Left ("not a tagged value: " <> show o)
  other -> Left ("not a tagged value: " <> show other)
  where
    fromBytes :: (Num a) => ByteString -> a
    fromBytes = foldl' (\acc w -> acc * 256 + fromIntegral w) 0
